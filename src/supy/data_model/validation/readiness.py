"""Unified two-level readiness kernel (``config_runnable`` vs ``run_ready``).

Provides the single shared readiness definition consumed by ``ValidationEngine``,
``suews validate``, MCP ``validate_config``, and ``SUEWSSimulation`` (#2348,
#2362, Decision 34):

- ``config_runnable``: YAML parses, all mandatory config-level rules completed
  (none ``incomplete``), and no blocking config-level issue remains. Default
  target for ``suews validate --dry-run``, ``supy.validate_config``, and MCP
  ``validate_config`` (``forcing="off"``).
- ``run_ready``: ``config_runnable`` PLUS all four runtime readiness checks
  (``forcing_data``, ``run_period``, ``restart_readiness``, and
  ``backend_readiness``) completed without blocking errors.
"""

from __future__ import annotations

from collections import OrderedDict
from collections.abc import Iterable, Mapping, Sequence
from dataclasses import dataclass, replace
from datetime import date, datetime
from enum import Enum
import hashlib
import json
import math
from pathlib import Path, PurePath
import struct
import threading
from typing import TYPE_CHECKING, Any

import numpy as np
import pandas as pd
from pydantic import BaseModel

from ..core.field_errors import StructuredRuleError
from .catalogue.rules_core import (
    ConfigVerdict,
    EvaluationReason,
    EvaluationStatus,
    RuleEvaluationRecord,
    compute_rule_verdict,
)
from .deciding_rules import (
    decide_on_forcing,
    findings_of,
    joined,
    records_of,
    rules_alone,
    rules_decide,
)
from .pipeline.report_schema import (
    SEVERITY_ERROR,
    SEVERITY_WARNING,
    Issue,
    PhaseReport,
    ValidationReport,
    public_yaml_path,
)
from .problem_codes import FIELD_MISSING, PARSE_FAILURE_CODES
from .saved_state import SavedStates, read_saved_states, saved_field

if TYPE_CHECKING:
    from ..._run_period import RunPeriod
    from ..._run_rust import CheckpointExportError
    from ...suews_sim import SUEWSSimulation
    from ..core.config import SUEWSConfig
    from ..core.site import Site
    from .deciding_rules import Report

RUN_READY_RULE_IDS: tuple[str, ...] = (
    "forcing_data",
    "run_period",
    "restart_readiness",
    "backend_readiness",
)

_VERDICT_SEVERITY_RANK: Mapping[str, int] = {
    "incomplete": 4,
    "cannot_run": 3,
    "partial": 2,
    "config_runnable": 1,
    "run_ready": 0,
}


@dataclass(frozen=True, slots=True)
class ReadinessSummary:
    """Structured two-level readiness summary derived from a ``ValidationReport``."""

    verdict: ConfigVerdict
    config_runnable: bool
    run_ready: bool
    forcing_checked: bool
    period_checked: bool
    restart_checked: bool
    backend_checked: bool
    missing_for_run_ready: tuple[str, ...] = ()

    def to_dict(self) -> dict[str, Any]:
        """Return a JSON-serialisable dictionary representation."""
        return {
            "verdict": self.verdict,
            "config_runnable": self.config_runnable,
            "run_ready": self.run_ready,
            "checks": {
                "forcing": self.forcing_checked,
                "period": self.period_checked,
                "restart": self.restart_checked,
                "backend": self.backend_checked,
            },
            "missing_for_run_ready": list(self.missing_for_run_ready),
        }


def combine_verdicts(verdicts: Sequence[ConfigVerdict]) -> ConfigVerdict:
    """Combine multiple file-level Tree-2 verdicts using worst-case precedence."""
    if not verdicts:
        return "partial"
    return max(verdicts, key=lambda v: _VERDICT_SEVERITY_RANK.get(v, 2))


def summarise_readiness(report: ValidationReport) -> ReadinessSummary:
    """Derive a :class:`ReadinessSummary` from a :class:`ValidationReport`."""
    completed_clean: set[str] = set()
    for rec in report.rule_evaluations:
        rid = rec.get("rule_id")
        if (
            isinstance(rid, str)
            and rid in RUN_READY_RULE_IDS
            and rec.get("status") == "completed"
            and not bool(rec.get("blocks", False))
            and rec.get("verdict") != "needs_input"
        ):
            completed_clean.add(rid)

    attested = bool(report._run_ready_checked)
    forcing_ok = attested or ("forcing_data" in completed_clean)
    period_ok = attested or ("run_period" in completed_clean)
    restart_ok = attested or ("restart_readiness" in completed_clean)
    backend_ok = attested or ("backend_readiness" in completed_clean)

    verdict = report.verdict
    missing: list[str] = []
    if verdict in {"config_runnable", "partial"}:
        if not forcing_ok:
            missing.append("forcing")
        if not period_ok:
            missing.append("period")
        if not restart_ok:
            missing.append("restart")
        if not backend_ok:
            missing.append("backend")

    return ReadinessSummary(
        verdict=verdict,
        config_runnable=verdict in {"config_runnable", "run_ready"},
        run_ready=verdict == "run_ready",
        forcing_checked=forcing_ok,
        period_checked=period_ok,
        restart_checked=restart_ok,
        backend_checked=backend_ok,
        missing_for_run_ready=tuple(missing),
    )


def _extract_site_gridids(raw_data: Any) -> list[int]:
    """Return site ``gridiv`` integers from a raw YAML mapping when present."""
    from .rules.site_kernels import extract_site_gridids  # ruff: ignore[import-outside-top-level]

    return extract_site_gridids(raw_data)


def _make_restart_issue(
    code: str, message: str, *, yaml_path: str | None = None
) -> Issue:
    """Build a blocking restart/runtime-readiness issue.

    The checkpoint is a command argument, not a configuration field, so a
    finding about it names no path (gh#2871).
    """
    return Issue(
        phase="C",
        severity=SEVERITY_ERROR,
        code=code,
        message=message,
        yaml_path=yaml_path,
        category="RUNTIME",
        verdict="needs_input",
        rule_id="restart_readiness",
    )


def _restart_error_result(
    code: str, message: str, *, yaml_path: str | None = None
) -> tuple[list[Issue], RuleEvaluationRecord]:
    """Build a blocking restart-readiness issue and rule evaluation record."""
    issue = _make_restart_issue(code, message, yaml_path=yaml_path)
    rec = RuleEvaluationRecord(
        rule_id="restart_readiness",
        status="completed",
        verdict="needs_input",
        blocks=True,
        issue_count=1,
    )
    return [issue], rec


def _validate_unique_site_gridids(config_obj: Any | None, raw_data: Any = None) -> None:
    """Enforce unique site ``gridiv`` values using the same guard as ``_run_rust``."""
    from ..._run_rust import (  # noqa: PLC0415
        _check_unique_grid_ids,
        _normalise_grid_id,
    )

    sites = getattr(config_obj, "sites", None)
    if sites is not None:
        list_gridiv = [_normalise_grid_id(site.gridiv) for site in sites]
    else:
        list_gridiv = _extract_site_gridids(raw_data)
    if list_gridiv:
        _check_unique_grid_ids(list_gridiv)


def _validate_streaming_output_preflight(
    config_obj: Any | None,
    *,
    sim: SUEWSSimulation | None = None,
) -> None:
    """Enforce streaming-output preflight shared by OOP and file-based readiness."""
    from ..._save import check_provisional_groups  # noqa: PLC0415
    from ...suews_sim import (  # noqa: PLC0415
        DEFAULT_OUTPUT_FREQ_SECONDS,
        SUEWSSimulation,
    )

    if sim is not None:
        if sim._stream_chunk() is None:
            return
        save_settings = sim._resolve_save_settings(None, {})
    else:
        if config_obj is None:
            return
        control = getattr(getattr(config_obj, "model", None), "control", None)
        output_control = getattr(control, "output", None)
        if getattr(output_control, "stream_chunk", None) is None:
            return
        freq = getattr(output_control, "freq", None)
        freq_s = int(DEFAULT_OUTPUT_FREQ_SECONDS if freq is None else freq)
        forcing_ctrl = getattr(control, "forcing", None)
        forcing_ts_ref = getattr(
            forcing_ctrl, "timestamp_reference", "local_standard_time"
        )
        save_settings = {
            "output_config": output_control,
            "forcing_timestamp_reference": forcing_ts_ref,
            "freq_s": freq_s,
        }

    SUEWSSimulation._check_stream_chunk(save_settings)
    list_keep = SUEWSSimulation._groups_saved(save_settings["output_config"])
    check_provisional_groups(
        list_keep, save_settings["output_config"].include_provisional
    )


def _check_checkpoint_tstep_json(ckpt: Any, expected_tstep: int | None) -> None:
    """Reject a checkpoint whose embedded ``timer.tstep`` differs from *expected_tstep*."""
    if expected_tstep is None:
        return
    for grid_id, state_json in sorted(ckpt.grid_states.items()):
        payload = json.loads(state_json) if isinstance(state_json, str) else state_json
        if not isinstance(payload, Mapping):
            continue
        timer = payload.get("timer")
        if not isinstance(timer, Mapping):
            continue
        ckpt_tstep = timer.get("tstep")
        if ckpt_tstep is not None and int(ckpt_tstep) != int(expected_tstep):
            raise ValueError(
                f"Checkpoint grid {grid_id} timestep {int(ckpt_tstep)} s does not match "
                f"configuration timestep {int(expected_tstep)} s."
            )


def _run_native_checkpoint_preflight(
    config_obj: Any, ckpt: Any, export_errors: list[CheckpointExportError] | None
) -> bool:
    """Record configuration export failures and let checkpoint errors propagate."""
    if config_obj is None:
        return False
    from ..._run_rust import (  # noqa: PLC0415
        CheckpointExportError,
        _check_rust_available,
        validate_checkpoint_preflight,
    )

    try:
        _check_rust_available()
    except Exception:
        return False
    try:
        validate_checkpoint_preflight(config_obj, ckpt)
    except CheckpointExportError as exc:
        if export_errors is not None:
            export_errors.append(exc)
        if exc.misfit is not None:
            raise exc.misfit from None
        return True
    return False


def _export_issues(
    error: CheckpointExportError, phases: Sequence[PhaseReport]
) -> list[Issue]:
    """Keep each native diagnostic unless the same input already has an error.

    The issue carries no ``yaml_path``: at the path of a damaged saved value the
    report would merge the two and show the saved one only. The message names it.
    """
    reported = {
        issue.yaml_path
        for phase in phases
        for issue in phase.issues
        if issue.severity == SEVERITY_ERROR and issue.rule_id != "saved_state_values"
    }
    return [
        Issue(
            phase="C",
            severity=SEVERITY_ERROR,
            code="value.invalid",
            message=message,
            category="CONFIG_CONSISTENCY",
            verdict="needs_input",
            rule_id="pydantic_model",
        )
        for message, path in error.faults
        if path is None or path not in reported
    ]


def _resolve_config_model_with_error(raw_data: Any) -> tuple[Any | None, str | None]:
    """Build a ``SUEWSConfig`` from *raw_data*, returning ``(config, error)``.

    *raw_data* is the document that the validator's entry has already converted.
    """
    if not isinstance(raw_data, Mapping):
        return None, "configuration mapping is unavailable"
    from ..core.config import SUEWSConfig  # noqa: PLC0415

    try:
        return SUEWSConfig._from_dict_impl(dict(raw_data), _entry_prepared=True), None
    except Exception as exc:
        return None, str(exc)


def _resolve_config_model_from_raw(raw_data: Any) -> Any | None:
    """Build a ``SUEWSConfig`` from *raw_data* when valid; return ``None`` otherwise."""
    config_obj, _ = _resolve_config_model_with_error(raw_data)
    return config_obj


def _check_checkpoint_compatibility(
    checkpoint: Any,
    cfg_data: Any,
    *,
    forcing_index: Any = None,
    tstep: int | None = None,
    config_obj: Any | None = None,
    duplicate_gridiv_reported: bool = False,
    export_errors: list[CheckpointExportError] | None = None,
) -> tuple[list[Issue], RuleEvaluationRecord]:
    """Validate an explicit checkpoint file or ``SUEWSCheckpoint`` against *cfg_data*.

    Enforces the same continuation schema/STEBBS contract
    (``validate_for_continuation``), unique site ``gridiv`` guard, site grid
    matching, timestep equality, temporal continuity
    (``validate_checkpoint_continuity``), and native Rust checkpoint preflight
    (decoder, DyOHM, EHC dimensions/finiteness, STEBBS buildings/nlayer) as
    :meth:`SUEWSSimulation.run`.
    """
    from ...suews_checkpoint import (  # noqa: PLC0415
        SUEWSCheckpoint,
        validate_checkpoint_continuity,
    )
    from .pipeline import structure_checks as phase_a  # noqa: PLC0415

    try:
        if isinstance(checkpoint, SUEWSCheckpoint):
            ckpt = checkpoint
        elif isinstance(checkpoint, (str, Path)):
            ckpt = SUEWSCheckpoint.from_file(checkpoint)
        else:
            raise TypeError(
                "checkpoint must be a SUEWSCheckpoint, str, or Path, "
                f"got {type(checkpoint).__name__}"
            )
        ckpt.validate_for_continuation()
    except Exception as exc:
        return _restart_error_result(
            "runtime.restart_invalid",
            f"Checkpoint cannot be used for restart: {exc}",
        )

    resolved_config = (
        config_obj
        if config_obj is not None
        else _resolve_config_model_from_raw(cfg_data)
    )
    preflight_blocked = False
    try:
        _validate_unique_site_gridids(resolved_config, cfg_data)
    except Exception as exc:
        if not duplicate_gridiv_reported:
            return _restart_error_result(
                "runtime.restart_invalid", str(exc), yaml_path="sites"
            )
        preflight_blocked = True

    if not preflight_blocked:
        expected_grids = (
            [
                int(getattr(site.gridiv, "value", site.gridiv))
                for site in resolved_config.sites
            ]
            if resolved_config is not None
            else _extract_site_gridids(cfg_data)
        )
        ckpt_grids = sorted(ckpt.grid_states.keys())
        if expected_grids and sorted(expected_grids) != ckpt_grids:
            return _restart_error_result(
                "runtime.restart_grid_mismatch",
                f"Checkpoint grids {ckpt_grids} do not match configuration "
                f"site grids {sorted(expected_grids)}.",
            )

    expected_tstep = tstep
    if expected_tstep is None and isinstance(cfg_data, Mapping):
        model_map = cfg_data.get("model")
        control_map = (
            model_map.get("control") if isinstance(model_map, Mapping) else None
        )
        if isinstance(control_map, Mapping):
            expected_tstep = phase_a._control_tstep(control_map)

    try:
        _check_checkpoint_tstep_json(ckpt, expected_tstep)
        if (
            forcing_index is not None
            and len(forcing_index) > 0
            and expected_tstep is not None
        ):
            validate_checkpoint_continuity(ckpt, forcing_index[0], expected_tstep)
        if not preflight_blocked:
            preflight_blocked = _run_native_checkpoint_preflight(
                resolved_config, ckpt, export_errors
            )
    except Exception as exc:
        return _restart_error_result("runtime.restart_invalid", str(exc))

    if preflight_blocked:
        return [], RuleEvaluationRecord(
            rule_id="restart_readiness", status="blocked", reason="upstream_failed"
        )

    return (
        [],
        RuleEvaluationRecord(
            rule_id="restart_readiness",
            status="completed",
            verdict=None,
            blocks=False,
            issue_count=0,
        ),
    )


def fitting_saved_states(
    checkpoint: Any,
    raw_data: Any,
    *,
    config_obj: Any | None = None,
    tstep: int | None = None,
    for_run: bool = False,
) -> SavedStates:
    """Return decoded starting values by grid, or an empty mapping if unusable.

    A grid, version or timestep mismatch, unreadable saved values or a failed
    native fit rules out all grids. When configuration export fails, the
    available values can still be judged. Native checks of layers and other
    state members must then wait until the configuration can be exported.
    During execution, leave a blocked export to the run's own error handler.
    """
    from ..._run_rust import _check_rust_available  # ruff: ignore[import-outside-top-level]
    from ...suews_checkpoint import (  # ruff: ignore[import-outside-top-level]
        SUEWSCheckpoint,
    )

    try:
        _check_rust_available()
        if not isinstance(checkpoint, SUEWSCheckpoint):
            checkpoint = SUEWSCheckpoint.from_file(checkpoint)
        saved = read_saved_states(checkpoint)
    except Exception:
        return {}
    issues, record = _check_checkpoint_compatibility(
        checkpoint, raw_data, tstep=tstep, config_obj=config_obj
    )
    if for_run and record.status == "blocked":
        return {}
    return {} if issues else saved


def _saved_states_for_config(
    checkpoint: Any, config: Any, *, for_run: bool = False
) -> SavedStates | None:
    """Return the saved starting values for a run of the built *config*."""
    if checkpoint is None:
        return None
    return fitting_saved_states(
        checkpoint,
        None,
        config_obj=config,
        tstep=int(_unwrap_ref_or_value(config.model.control.tstep)),
        for_run=for_run,
    )


def _validate_forcing_frame_against_physics(
    forcing_frame: Any,
    *,
    physics_obj: Any | None,
    physics_dict: Mapping[str, Any] | None,
    document: Mapping[str, Any] | None = None,
    times: tuple[RunPeriod, pd.DatetimeIndex, int] | None = None,
    alone_out: list[Report] | None = None,
) -> list[str]:
    """Run the runtime physics-aware forcing checks shared with ``SUEWSSimulation.run``.

    With a *document* and ``SUEWS_VALIDATOR=graph``, the rules kept as data say what its
    options need of the rows. They then get every fact about the run, for which *times*
    has what ``run_times`` takes. So each rule on the run is judged here, also one that
    the check of the period alone has too few facts for. What the rules say that stand
    beside no function is added to *alone_out*.
    """
    from ..._check import check_forcing  # noqa: PLC0415
    from ..core.forcing_validation import (  # noqa: PLC0415
        list_unmet_requirements,
        validate_forcing_columns_against_physics,
    )

    errs: list[str] = []
    if physics_obj is not None and document is not None and rules_decide():
        from .forcing_facts import (  # ruff: ignore[import-outside-top-level]
            run_facts,
            run_times,
        )

        said = list_unmet_requirements(forcing_frame, physics_obj)
        try:
            facts = run_facts(forcing_frame) | run_times(*times)
            found, left = decide_on_forcing(said, document, facts, alone_out=alone_out)
        except Exception as exc:  # What the function says counts all the same.
            found, left = [f"The rules failed: {exc}"], said
        if found or left:
            return [*filter(None, [" ".join(found)]), *left]
    elif physics_obj is not None:
        validate_forcing_columns_against_physics(forcing_frame, physics_obj)
    list_issues = check_forcing(
        forcing_frame,
        physics=dict(physics_dict) if isinstance(physics_dict, Mapping) else None,
    )
    if isinstance(list_issues, list) and list_issues:
        errs.extend(str(item) for item in list_issues)
    return errs


def _load_effective_config_forcing(
    cfg_data: Any, source_path: Path
) -> tuple[Any | None, int | None]:
    """Load the effective combined forcing DataFrame for *cfg_data* as runtime does.

    Without a valid time step there is no such forcing: both are None.
    """
    from .pipeline import structure_checks as phase_a  # noqa: PLC0415

    if not isinstance(cfg_data, Mapping):
        raise ValueError("Configuration data is unavailable for forcing load.")
    model = cfg_data.get("model")
    control = model.get("control") if isinstance(model, Mapping) else None
    if not isinstance(control, Mapping):
        raise ValueError("Configuration is missing model.control for forcing load.")

    present, raw_forcing = phase_a._resolve_forcing_file_entry(control)
    forcing_file_path = phase_a._unwrap_ref(raw_forcing)
    if not present or forcing_file_path in (None, "", []):
        raise ValueError("Forcing file path is missing or runtime-deferred.")

    tstep = phase_a._control_tstep(control)
    if tstep is None:
        return None, None
    df_forcing = phase_a._load_forcing_frame(
        forcing_file_path, source_path.parent, tstep
    )
    return df_forcing, tstep


def _resolve_forcing_physics_inputs(
    cfg_data: Mapping[str, Any],
) -> tuple[Any | None, Mapping[str, Any] | None]:
    """Extract ``(physics_obj, physics_dict)`` from *cfg_data* for forcing checks."""
    config_obj = _resolve_config_model_from_raw(cfg_data)
    physics_obj = (
        getattr(getattr(config_obj, "model", None), "physics", None)
        if config_obj is not None
        else None
    )
    if physics_obj is not None and hasattr(physics_obj, "model_dump"):
        return physics_obj, physics_obj.model_dump(mode="python")
    model = cfg_data.get("model")
    raw_phys = model.get("physics") if isinstance(model, Mapping) else None
    return physics_obj, raw_phys if isinstance(raw_phys, Mapping) else None


def _forcing_failure(
    exc: Exception, *, period_path: str
) -> tuple[list[Issue], RuleEvaluationRecord]:
    """Distinguish a prepared timestep conflict from a run-period failure."""
    from ..._check import ForcingCadenceError  # ruff: ignore[import-outside-top-level]

    cadence = isinstance(exc, ForcingCadenceError)
    rule_id = "forcing_data" if cadence else "run_period"
    issue = Issue(
        phase="A",
        severity=SEVERITY_ERROR,
        code="forcing.timestep_mismatch" if cadence else "forcing.run_period",
        message=str(exc),
        yaml_path="model.control.tstep" if cadence else period_path,
        category="FORCING",
        verdict="needs_input",
        rule_id=rule_id,
    )
    return [issue], RuleEvaluationRecord(
        rule_id=rule_id,
        status="completed",
        verdict="needs_input",
        blocks=True,
        issue_count=1,
    )


def _with_run_rules(
    issues: list[Issue],
    records: list[RuleEvaluationRecord],
    phases: Sequence[PhaseReport],
    document: Any,
    alone: Sequence[Report],
    unheard: tuple[str, str] = ("blocked", "upstream_failed"),
) -> list[RuleEvaluationRecord]:
    """Add what the rules on the run say that stand alone; return the records with theirs.

    *alone* has their reports. Without one, *unheard* says why they were not asked. A rule
    under the id of a check in an earlier phase is counted there, in a record that takes
    the place of the earlier one.
    """
    from .forcing_facts import RUN  # ruff: ignore[import-outside-top-level]

    if not rules_decide() or not (rules := rules_alone(RUN)):
        return records
    for gives, severity in (
        ("cannot run", SEVERITY_ERROR),
        ("doubt", SEVERITY_WARNING),
    ):
        issues.extend(
            Issue(
                phase="C",
                severity=severity,
                code=finding.code,
                message=finding.message,
                yaml_path=finding.path,
                site_index=finding.site_index,
                category=finding.category,
                suggested_value=finding.fix,
                verdict="needs_input" if severity == SEVERITY_ERROR else "notice",
                rule_id=finding.rule_id,
            )
            for report in alone
            for finding in findings_of(report.findings, document, gives)
        )
    how_judged = records_of(rules, alone, unheard)
    shared = {record.rule_id for record in how_judged if record.issue_count}
    shared -= {record.rule_id for record in records}
    earlier = [
        RuleEvaluationRecord(**record)
        for phase in phases
        for record in phase.rule_evaluations
        if record["rule_id"] in shared
    ]
    _drop_rule_evaluation_records(phases, {record.rule_id for record in earlier})
    known = {record["rule_id"] for phase in phases for record in phase.rule_evaluations}
    return joined(
        [*records, *earlier],
        [record for record in how_judged if record.rule_id not in known],
    )


def _validate_effective_config_forcing_and_period(
    cfg_data: Any, source_path: Path, alone_out: list[Report] | None = None
) -> tuple[Any | None, int | None, list[Issue], RuleEvaluationRecord]:
    """Validate effective resampled forcing, period coverage, and slice for *cfg_data*.

    Loads and resamples single-file, one-element-list, and multi-file forcing
    (using ``on_conflict="error"``) even when ``start_time`` and ``end_time``
    are both unset, then runs the same physics-aware forcing checks as
    :meth:`SUEWSSimulation.run` on the selected model-timestep frame. What the rules on
    the run say that stand beside no function is added to *alone_out*.
    """
    from ...suews_sim import _resolve_and_select  # ruff: ignore[import-outside-top-level]
    from .pipeline import structure_checks as phase_a  # noqa: PLC0415

    tstep: int | None = None
    try:
        df_forcing, tstep = _load_effective_config_forcing(cfg_data, source_path)
        if tstep is None:
            waits = RuleEvaluationRecord(
                rule_id="run_period", status="blocked", reason="upstream_failed"
            )
            return None, None, [], waits
        control = cfg_data.get("model", {}).get("control", {})
        bounds = [
            phase_a._unwrap_ref(control.get(name))
            for name in ("start_time", "end_time")
        ]
        period, df_slice, _ = _resolve_and_select(df_forcing, *bounds, tstep=tstep)
        physics_obj, physics_dict = _resolve_forcing_physics_inputs(cfg_data)
        forcing_issues = _validate_forcing_frame_against_physics(
            df_slice,
            physics_obj=physics_obj,
            physics_dict=physics_dict,
            document=cfg_data,
            times=(period, df_forcing.index, tstep),
            alone_out=alone_out,
        )
        if forcing_issues:
            raise ValueError("; ".join(forcing_issues))
    except Exception as exc:
        issues, rec = _forcing_failure(exc, period_path="model.control.forcing")
        return None, tstep, issues, rec

    return (
        df_slice.index,
        tstep,
        [],
        RuleEvaluationRecord(rule_id="run_period", status="completed"),
    )


def _probe_backend_readiness(
    *, blocking: bool
) -> tuple[list[Issue], RuleEvaluationRecord]:
    """Check whether the compiled Rust simulation backend is importable and layout-compatible."""
    from ..._run_rust import (  # noqa: PLC0415
        _check_rust_available,
        _validate_output_layout,
    )

    try:
        rust_module = _check_rust_available()
        _validate_output_layout(rust_module)
    except Exception as exc:
        if blocking:
            issue = Issue(
                phase="C",
                severity=SEVERITY_ERROR,
                code="runtime.backend_unavailable",
                message=f"Simulation backend is unavailable: {exc}",
                yaml_path="model.physics",
                category="RUNTIME",
                verdict="needs_input",
                rule_id="backend_readiness",
            )
            return (
                [issue],
                RuleEvaluationRecord(
                    rule_id="backend_readiness",
                    status="completed",
                    verdict="needs_input",
                    blocks=True,
                    issue_count=1,
                    error=str(exc),
                ),
            )
        return (
            [],
            RuleEvaluationRecord(
                rule_id="backend_readiness",
                status="blocked",
                reason="backend_unavailable",
                verdict=None,
                blocks=False,
                issue_count=0,
                error=str(exc),
            ),
        )

    return (
        [],
        RuleEvaluationRecord(
            rule_id="backend_readiness",
            status="completed",
            verdict=None,
            blocks=False,
            issue_count=0,
        ),
    )


def _phase_a_forcing_completed_clean(phases: Sequence[PhaseReport]) -> bool:
    """Return True when Phase A recorded a clean, non-deferred ``forcing_data`` pass."""
    for phase_rep in phases:
        if phase_rep.phase != "A":
            continue
        for rec in phase_rep.rule_evaluations:
            if (
                rec.get("rule_id") == "forcing_data"
                and rec.get("status") == "completed"
                and not bool(rec.get("blocks", False))
            ):
                return True
    return False


def _phase_a_forcing_deferred(phases: Sequence[PhaseReport]) -> bool:
    """Return True when Phase A recorded ``forcing_data`` as deferred."""
    for phase_rep in phases:
        if phase_rep.phase != "A":
            continue
        for rec in phase_rep.rule_evaluations:
            if (
                rec.get("rule_id") == "forcing_data"
                and rec.get("status") == "blocked"
                and rec.get("reason") == "deferred_input"
            ):
                return True
    return False


_LOAD_PARSE_FAILURE_CODES: frozenset[str] = PARSE_FAILURE_CODES | frozenset({
    "document.unreadable",
    "document.invalid",
})


def _phase_a_forcing_parse_failed(phases: Sequence[PhaseReport]) -> bool:
    """Return True when Phase A recorded ``forcing_data`` as blocked by parse failure."""
    for phase_rep in phases:
        if phase_rep.phase != "A":
            continue
        for rec in phase_rep.rule_evaluations:
            if (
                rec.get("rule_id") == "forcing_data"
                and rec.get("status") == "blocked"
                and rec.get("reason") == "parse_failed"
            ):
                return True
    return False


def _has_parse_failure_issue(phases: Sequence[PhaseReport]) -> bool:
    """Return True when *phases* records a read, parse, or graph-refusal error."""
    return any(
        issue.code in _LOAD_PARSE_FAILURE_CODES
        for phase_rep in phases
        for issue in phase_rep.issues
    )


def missing_run_ready_records(
    phases: Sequence[PhaseReport],
    *,
    forcing: str,
    checkpoint_requested: bool = False,
) -> list[dict[str, Any]]:
    """Return serialised records for any ``RUN_READY_RULE_IDS`` absent from *phases*.

    The rules on the forcing that stand beside no function wait for the same.
    Used on load/parse-failure, early policy-stop, and error-gated paths where
    :func:`evaluate_runtime_readiness_for_config` does not run (or when a
    preceding phase aborted before emitting ``forcing_data``).
    """
    present = {
        rec.get("rule_id")
        for phase_rep in phases
        for rec in phase_rep.rule_evaluations
        if isinstance(rec, Mapping)
    }
    from .forcing_facts import FORCING, RUN  # ruff: ignore[import-outside-top-level]

    asked = dict.fromkeys(RUN_READY_RULE_IDS)
    if rules_decide():
        asked |= {bound.rule.rule_id: None for bound in rules_alone(FORCING, RUN)}
    missing = [rid for rid in asked if rid not in present]
    if not missing:
        return []
    if _phase_a_forcing_parse_failed(phases) or _has_parse_failure_issue(phases):
        status: EvaluationStatus = "blocked"
        reason: EvaluationReason = "parse_failed"
    elif forcing != "on":
        status = "not_applicable"
        reason = "disabled"
    elif _phase_a_forcing_deferred(phases):
        status = "blocked"
        reason = "deferred_input"
    else:
        status = "blocked"
        reason = "upstream_failed"
    records: list[dict[str, Any]] = []
    for rid in missing:
        rec_status = status
        rec_reason = reason
        if (
            checkpoint_requested
            and rid == "restart_readiness"
            and status == "not_applicable"
            and reason == "disabled"
        ):
            rec_status = "blocked"
            rec_reason = "upstream_failed"
        records.append(
            RuleEvaluationRecord(
                rule_id=rid, status=rec_status, reason=rec_reason
            ).to_dict()
        )
    return records


def _plain_error_code(exc: BaseException) -> str:
    """Name the problem of an engine-contract refusal that carries no finding.

    A null on a field that takes none names its field and is named by the
    field's read condition (gh#2870); a refusal that names its problem
    (``WrongTypeError``) keeps it; any other refusal is ``value.invalid``.
    """
    from ..core.field_errors import NullValueError, WrongTypeError  # ruff: ignore[import-outside-top-level]
    from .read_conditions import absent_field_code  # ruff: ignore[import-outside-top-level]

    if isinstance(exc, NullValueError):
        return absent_field_code(exc.path, unresolved=FIELD_MISSING)
    if isinstance(exc, WrongTypeError):
        return exc.code
    return "value.invalid"


def _check_config_engine_contract(
    config_obj: Any | None,
    config_err: str | None,
    *,
    rule_id_on_missing: str = "pydantic_model",
    just_built: bool = True,
) -> list[Issue]:
    """Validate configuration-only execution invariants via ``validate_for_engine()``.

    *config_obj* is a model the loader has just built from the document
    under check, unchanged since (or ``None`` when the build failed), so the
    exit gate does not rebuild it again (gh#2867).
    """
    if config_obj is None:
        return [
            Issue(
                phase="C",
                severity=SEVERITY_ERROR,
                code="config.unavailable",
                message=(
                    "Could not reconstruct configuration for runtime readiness: "
                    f"{config_err}"
                ),
                category="CONFIG_CONSISTENCY",
                verdict="needs_input",
                rule_id=rule_id_on_missing,
            )
        ]
    recorded: list[Any] = []
    if hasattr(config_obj, "__dict__"):
        config_obj.__dict__["_engine_contract_findings"] = recorded
    from ..core import exit_gate  # ruff: ignore[import-outside-top-level]

    try:
        if just_built:
            with exit_gate.just_built(config_obj):
                config_obj.validate_for_engine()
        else:
            config_obj.validate_for_engine()
    except Exception as exc:
        findings = (
            exc.findings
            if isinstance(exc, StructuredRuleError)
            else tuple(recorded)
        )
        if findings:
            return [
                Issue(
                    phase="C",
                    severity=SEVERITY_ERROR,
                    code=finding.code,
                    message=finding.message,
                    yaml_path=finding.path,
                    site_index=finding.site_index,
                    category=finding.category or "CONFIG_CONSISTENCY",
                    suggested_value=finding.fix if finding.category else None,
                    verdict="needs_input",
                    rule_id=finding.rule_id,
                )
                for finding in findings
            ]
        return [
            Issue(
                phase="C",
                severity=SEVERITY_ERROR,
                code=_plain_error_code(exc),
                message=str(exc),
                category="CONFIG_CONSISTENCY",
                verdict="needs_input",
                rule_id="pydantic_model",
            )
        ]
    finally:
        if hasattr(config_obj, "__dict__"):
            config_obj.__dict__.pop("_engine_contract_findings", None)
    return []


def _evaluate_config_restart_readiness(
    cfg_data: Any,
    config_obj: Any | None,
    config_err: str | None,
    *,
    checkpoint: Any,
    forcing_index: Any,
    tstep: int | None,
    export_errors: list[CheckpointExportError],
    duplicate_gridiv_reported: bool = False,
) -> tuple[list[Issue], RuleEvaluationRecord]:
    """Evaluate grid-ID uniqueness, checkpoint compatibility, and streaming preflight."""
    restart_issues: list[Issue] = []
    if config_obj is None:
        restart_issues.extend(
            _check_config_engine_contract(
                None, config_err, rule_id_on_missing="restart_readiness"
            )
        )
    ckpt_rec: RuleEvaluationRecord | None = None
    if checkpoint is not None:
        ckpt_issues, ckpt_rec = _check_checkpoint_compatibility(
            checkpoint,
            cfg_data,
            forcing_index=forcing_index,
            export_errors=export_errors,
            tstep=tstep,
            config_obj=config_obj,
            duplicate_gridiv_reported=duplicate_gridiv_reported,
        )
        restart_issues.extend(ckpt_issues)
    else:
        try:
            _validate_unique_site_gridids(config_obj, cfg_data)
        except Exception as exc:
            if not duplicate_gridiv_reported:
                restart_issues.append(
                    _make_restart_issue(
                        "runtime.restart_invalid", str(exc), yaml_path="sites"
                    )
                )
    if config_obj is not None:
        try:
            _validate_streaming_output_preflight(config_obj)
        except Exception as exc:
            restart_issues.append(
                _make_restart_issue(
                    "runtime.restart_invalid",
                    str(exc),
                    yaml_path="model.control.output",
                )
            )
    if ckpt_rec is not None and ckpt_rec.status == "blocked" and not restart_issues:
        return restart_issues, ckpt_rec
    rec = RuleEvaluationRecord(
        rule_id="restart_readiness",
        status="completed",
        verdict=compute_rule_verdict(
            status="completed",
            has_issue=bool(restart_issues),
            fix="none",
            blocks=bool(restart_issues),
        ),
        blocks=bool(restart_issues),
        issue_count=len(restart_issues),
    )
    return restart_issues, rec


def evaluate_runtime_readiness_for_config(
    cfg_data: Any,
    *,
    source_path: Path | None,
    forcing: str,
    phases: Sequence[PhaseReport],
    checkpoint: Any = None,
) -> tuple[list[Issue], list[RuleEvaluationRecord]]:
    """Evaluate configuration-only engine invariants and runtime readiness checks.

    Configuration-only execution invariants (``SUEWSConfig.validate_for_engine()``)
    are enforced whenever the upstream configuration phases succeeded, regardless
    of whether ``forcing`` is ``"off"`` or ``"on"``.

    When ``forcing == "on"`` and Phase A's ``forcing_data`` check completed cleanly
    against a concrete forcing file (not runtime-deferred ``forcing.file: null``),
    this also records completion evidence for ``run_period``, ``restart_readiness``,
    and ``backend_readiness`` so :attr:`ValidationReport.verdict` advances from
    ``config_runnable`` to ``run_ready`` whenever the compiled execution backend
    is present and output-layout compatible.

    If the compiled backend is unavailable in a pure-Python source environment,
    ``backend_readiness`` is recorded as ``blocked`` (``backend_unavailable``,
    non-blocking) so config
    validity remains intact while the verdict honestly stays ``config_runnable``.
    An explicit invalid ``checkpoint`` always emits a blocking error.
    """
    issues: list[Issue] = []
    config_obj, config_err = _resolve_config_model_with_error(cfg_data)
    export_errors: list[CheckpointExportError] = []

    def report_export_failure() -> None:
        if export_errors:
            # Collect structured engine findings even alongside upstream errors.
            # An export can also fail after the engine contracts have passed.
            issues.extend(
                _check_config_engine_contract(config_obj, config_err)
                or _export_issues(export_errors[0], phases)
            )
        elif not any(phase.has_errors for phase in phases):
            issues.extend(_check_config_engine_contract(config_obj, config_err))

    duplicate_gridiv_reported = any(
        issue.rule_id == "site_gridiv_unique"
        for phase in phases
        for issue in phase.issues
    )
    if not (
        forcing == "on"
        and source_path is not None
        and _phase_a_forcing_completed_clean(phases)
    ):
        if _phase_a_forcing_parse_failed(phases) or _has_parse_failure_issue(phases):
            gate_status: EvaluationStatus = "blocked"
            gate_reason: EvaluationReason = "parse_failed"
        elif forcing != "on":
            gate_status = "not_applicable"
            gate_reason = "disabled"
        elif source_path is None or _phase_a_forcing_deferred(phases):
            gate_status = "blocked"
            gate_reason = "deferred_input"
        else:
            gate_status = "blocked"
            gate_reason = "upstream_failed"
        restart_record = RuleEvaluationRecord(
            rule_id="restart_readiness", status=gate_status, reason=gate_reason
        )
        if checkpoint is not None:
            ckpt_issues, restart_record = _check_checkpoint_compatibility(
                checkpoint,
                cfg_data,
                config_obj=config_obj,
                export_errors=export_errors,
                duplicate_gridiv_reported=duplicate_gridiv_reported,
            )
            issues.extend(ckpt_issues)
            if (
                not ckpt_issues
                and restart_record.status == "completed"
                and (gate_reason == "parse_failed" or config_obj is None)
            ):
                unverified_reason: EvaluationReason = (
                    "parse_failed"
                    if gate_reason == "parse_failed"
                    else "upstream_failed"
                )
                restart_record = RuleEvaluationRecord(
                    rule_id="restart_readiness",
                    status="blocked",
                    reason=unverified_reason,
                )
        report_export_failure()
        gate_records = [
            RuleEvaluationRecord(
                rule_id="run_period", status=gate_status, reason=gate_reason
            ),
            restart_record,
            RuleEvaluationRecord(
                rule_id="backend_readiness", status=gate_status, reason=gate_reason
            ),
        ]
        return issues, _with_run_rules(
            issues, gate_records, phases, cfg_data, [], (gate_status, gate_reason)
        )

    alone: list[Report] = []
    selected_index, tstep, period_issues, period_record = (
        _validate_effective_config_forcing_and_period(cfg_data, source_path, alone)
    )
    issues.extend(period_issues)

    restart_issues, restart_record = _evaluate_config_restart_readiness(
        cfg_data,
        config_obj,
        config_err,
        checkpoint=checkpoint,
        forcing_index=selected_index,
        export_errors=export_errors,
        tstep=tstep,
        duplicate_gridiv_reported=duplicate_gridiv_reported,
    )
    report_export_failure()
    issues.extend(restart_issues)

    backend_issues, backend_record = _probe_backend_readiness(blocking=False)
    issues.extend(backend_issues)
    records = [period_record]
    if period_record.rule_id == "forcing_data":
        _drop_rule_evaluation_records(phases, ("forcing_data",))
        # The record that is left counts what was found in the file before, too.
        told = sum(i.rule_id == "forcing_data" for p in phases for i in p.issues)
        records = [replace(period_record, issue_count=period_record.issue_count + told)]
        records.append(
            RuleEvaluationRecord(
                rule_id="run_period", status="blocked", reason="upstream_failed"
            )
        )
    records += [restart_record, backend_record]
    return issues, _with_run_rules(issues, records, phases, cfg_data, alone)


def _resolve_sim_config(
    sim: SUEWSSimulation | SUEWSConfig | Mapping[str, Any],
    mode: str,
) -> tuple[Any | None, ValidationReport | None]:
    """Return ``(config_obj, error_report)`` for *sim*."""
    from ...suews_sim import SUEWSSimulation as _SimCls  # noqa: PLC0415
    from ..core.config import SUEWSConfig  # ruff: ignore[import-outside-top-level]

    if isinstance(sim, (SUEWSConfig, Mapping)):
        return sim, None
    config_obj = getattr(sim, "_config", None)
    df_state_init = getattr(sim, "_df_state_init", None)
    if config_obj is None and df_state_init is not None:
        try:
            config_obj = _SimCls._reconstruct_config_from_state(df_state_init)
        except Exception as exc:
            err_report = ValidationReport(
                phases=[
                    PhaseReport(
                        phase="C",
                        issues=[
                            Issue(
                                phase="C",
                                severity=SEVERITY_ERROR,
                                code="config.unavailable",
                                message=f"Could not reconstruct configuration from state: {exc}",
                                category="CONFIG_CONSISTENCY",
                                verdict="needs_input",
                                rule_id="pydantic_model",
                            )
                        ],
                    )
                ],
                _render_mode=mode,
            )
            return None, err_report
    if config_obj is None:
        err_report = ValidationReport(
            phases=[
                PhaseReport(
                    phase="A",
                    issues=[
                        Issue(
                            phase="A",
                            severity=SEVERITY_ERROR,
                            code="config.unavailable",
                            message="No configuration loaded. Use update_config() first.",
                            category="PIPELINE",
                            verdict="needs_input",
                            rule_id="schema_completeness",
                        )
                    ],
                )
            ],
            _render_mode=mode,
        )
        return None, err_report
    return config_obj, None


def _check_sim_run_period(
    config_obj: Any,
    df_forcing: Any,
    *,
    start_date: Any,
    end_date: Any,
    clip_to_forcing: bool,
) -> tuple[Any | None, list[Issue], RuleEvaluationRecord]:
    """Validate and slice forcing against the requested run period."""
    from ...suews_sim import _select_run_forcing  # ruff: ignore[import-outside-top-level]

    control = getattr(getattr(config_obj, "model", None), "control", None)
    eff_start = (
        getattr(control, "start_time", None) if start_date is None else start_date
    )
    eff_end = getattr(control, "end_time", None) if end_date is None else end_date
    try:
        tstep_cfg = config_obj.model.control.tstep
        tstep_val = int(getattr(tstep_cfg, "value", tstep_cfg))
        df_slice, _ = _select_run_forcing(
            df_forcing,
            eff_start,
            eff_end,
            clip_to_forcing=clip_to_forcing,
            tstep=tstep_val,
        )
    except Exception as exc:
        issues, rec = _forcing_failure(exc, period_path="model.control.start_time")
        return None, issues, rec

    return (
        df_slice,
        [],
        RuleEvaluationRecord(rule_id="run_period", status="completed"),
    )


def _judge_sim_run(
    config_obj: Any, df_forcing: Any, df_slice: Any, bounds: tuple[Any, Any], clip: bool
) -> list[Report]:
    """Return what the rules on the run say that stand alone, on forcing in memory."""
    from ...suews_sim import judge_selected_rows  # ruff: ignore[import-outside-top-level]

    if df_slice is None or not isinstance(df_forcing.index, pd.DatetimeIndex):
        return []
    report = judge_selected_rows(
        config_obj, df_forcing, df_slice, *bounds, clip_to_forcing=clip
    )
    return [] if report is None else [report]


def _check_sim_forcing(
    config_obj: Any, forcing_frame: Any
) -> tuple[list[Issue], RuleEvaluationRecord]:
    """Validate forcing columns and contents against active physics."""
    forcing_errs: list[str] = []
    try:
        physics = getattr(getattr(config_obj, "model", None), "physics", None)
        physics_dict = (
            physics.model_dump(mode="python")
            if physics is not None and hasattr(physics, "model_dump")
            else None
        )
        forcing_errs.extend(
            _validate_forcing_frame_against_physics(
                forcing_frame, physics_obj=physics, physics_dict=physics_dict
            )
        )
    except Exception as exc:
        forcing_errs.append(str(exc))

    issues = [
        Issue(
            phase="A",
            severity=SEVERITY_ERROR,
            code="forcing.invalid",
            message=msg,
            yaml_path="model.control.forcing",
            category="FORCING",
            verdict="needs_input",
            rule_id="forcing_data",
        )
        for msg in forcing_errs
    ]
    rec = RuleEvaluationRecord(
        rule_id="forcing_data",
        status="completed",
        verdict=compute_rule_verdict(
            status="completed",
            has_issue=bool(forcing_errs),
            fix="none",
            blocks=bool(forcing_errs),
        ),
        blocks=bool(forcing_errs),
        issue_count=len(forcing_errs),
    )
    return issues, rec


def _check_sim_restart(
    sim: SUEWSSimulation,
    config_obj: Any,
    df_forcing_slice: Any | None,
    *,
    duplicate_gridiv_reported: bool = False,
    missing_forcing_reason: EvaluationReason = "upstream_failed",
    export_errors: list[CheckpointExportError] | None = None,
) -> tuple[list[Issue], RuleEvaluationRecord]:
    """Validate initial state, unique site IDs, checkpoint preflight/continuity, and streaming output."""
    restart_issues: list[Issue] = []
    if getattr(sim, "_df_state_init", None) is None:
        restart_issues.append(
            _make_restart_issue(
                "runtime.restart_invalid",
                "No initial state loaded. Use update_config() first.",
            )
        )

    preflight_blocked = False
    try:
        _validate_unique_site_gridids(config_obj)
    except Exception as exc:
        preflight_blocked = True
        if not duplicate_gridiv_reported:
            restart_issues.append(
                _make_restart_issue(
                    "runtime.restart_invalid", str(exc), yaml_path="sites"
                )
            )

    checkpoint = getattr(sim, "_checkpoint", None)
    if checkpoint is not None:
        try:
            checkpoint.validate_for_continuation()
            tstep_val = getattr(
                getattr(getattr(config_obj, "model", None), "control", None),
                "tstep",
                None,
            )
            tstep_int = (
                int(getattr(tstep_val, "value", tstep_val))
                if tstep_val is not None
                else None
            )
            _check_checkpoint_tstep_json(checkpoint, tstep_int)
            if df_forcing_slice is not None:
                sim._validate_continuation_forcing(df_forcing_slice)
            if not preflight_blocked:
                preflight_blocked = _run_native_checkpoint_preflight(
                    config_obj, checkpoint, export_errors
                )
        except Exception as exc:
            restart_issues.append(
                _make_restart_issue(
                    "runtime.restart_invalid", str(exc)
                )
            )

    try:
        _validate_streaming_output_preflight(config_obj, sim=sim)
    except Exception as exc:
        restart_issues.append(
            _make_restart_issue(
                "runtime.restart_invalid",
                str(exc),
                yaml_path="model.control.output",
            )
        )

    if preflight_blocked and checkpoint is not None and not restart_issues:
        return (
            restart_issues,
            RuleEvaluationRecord(
                rule_id="restart_readiness",
                status="blocked",
                reason="upstream_failed",
            ),
        )

    if (
        checkpoint is not None
        and bool(getattr(sim, "_check_continuity", True))
        and df_forcing_slice is None
        and not restart_issues
    ):
        return (
            restart_issues,
            RuleEvaluationRecord(
                rule_id="restart_readiness",
                status="blocked",
                reason=missing_forcing_reason,
            ),
        )

    rec = RuleEvaluationRecord(
        rule_id="restart_readiness",
        status="completed",
        verdict=compute_rule_verdict(
            status="completed",
            has_issue=bool(restart_issues),
            fix="none",
            blocks=bool(restart_issues),
        ),
        blocks=bool(restart_issues),
        issue_count=len(restart_issues),
    )
    return restart_issues, rec


def _drop_rule_evaluation_records(
    phases: Sequence[PhaseReport],
    rule_ids: Iterable[str],
) -> None:
    """Drop prior evaluation records for *rule_ids* across *phases*."""
    drop = frozenset(rule_ids)
    if not drop:
        return
    for phase_rep in phases:
        evals = phase_rep.extra.get("rule_evaluations", [])
        if isinstance(evals, list):
            phase_rep.extra["rule_evaluations"] = [
                rec
                for rec in evals
                if not (isinstance(rec, Mapping) and rec.get("rule_id") in drop)
            ]


def _merge_runtime_phase_records(
    phases: list[PhaseReport],
    runtime_issues: list[Issue],
    runtime_records: list[RuleEvaluationRecord],
) -> list[PhaseReport]:
    """Attach runtime evaluation records and issues to Phase C."""
    from .pipeline.report_schema import (  # ruff: ignore[import-outside-top-level]
        filter_duplicate_runtime_issues,
        merge_phase_findings,
        populate_blocked_rules,
    )

    _drop_rule_evaluation_records(phases, (rec.rule_id for rec in runtime_records))

    deduped_runtime = filter_duplicate_runtime_issues(phases, runtime_issues)
    kept_ids = {id(issue) for issue in deduped_runtime}
    dropped_by_rule: dict[str, int] = {}
    absorbed_error_rules: set[str] = set()
    for issue in runtime_issues:
        if id(issue) not in kept_ids:
            rid = (issue.rule_id or "").strip()
            if rid:
                dropped_by_rule[rid] = dropped_by_rule.get(rid, 0) + 1
                if issue.severity == SEVERITY_ERROR:
                    absorbed_error_rules.add(rid)
    if dropped_by_rule:
        runtime_records = [
            replace(
                rec,
                issue_count=max(0, rec.issue_count - dropped_by_rule[rec.rule_id]),
            )
            if rec.rule_id in dropped_by_rule
            else rec
            for rec in runtime_records
        ]
    target_phase = next((p for p in phases if p.phase == "C"), None)
    if target_phase is None:
        target_phase = PhaseReport(phase="C")
        phases.append(target_phase)
    target_phase._absorbed_error_rules.update(absorbed_error_rules)
    target_phase.issues.extend(deduped_runtime)
    existing = target_phase.extra.get("rule_evaluations", [])
    target_phase.extra["rule_evaluations"] = [
        *(list(existing) if isinstance(existing, list) else []),
        *(rec.to_dict() for rec in runtime_records),
    ]
    merge_phase_findings(phases)
    populate_blocked_rules(phases)
    return phases


def assess_simulation_readiness(
    sim: SUEWSSimulation | SUEWSConfig | Mapping[str, Any],
    *,
    start_date: Any = None,
    end_date: Any = None,
    clip_to_forcing: bool = False,
    mode: str = "dev",
) -> ValidationReport:
    """Assess two-level readiness (``config_runnable`` vs ``run_ready``) for a simulation or live config.

    A bare config has no simulation forcing or checkpoint to check.
    A raw mapping receives the configuration checks only.
    Runs the same unified config validation engine as ``supy.validate_config``
    plus live ``validate_for_engine()``, forcing validation, run-period coverage,
    checkpoint/restart continuity, and Rust backend checks.
    """
    from .engine import ValidationEngine  # noqa: PLC0415

    config_obj, cfg_error = _resolve_sim_config(sim, mode)
    if cfg_error is not None:
        if cfg_error.phases:
            missing_rt = missing_run_ready_records(cfg_error.phases, forcing="on")
            if missing_rt:
                tail = cfg_error.phases[-1]
                existing = tail.extra.get("rule_evaluations", [])
                tail.extra["rule_evaluations"] = [
                    *(list(existing) if isinstance(existing, list) else []),
                    *missing_rt,
                ]
        return cfg_error

    # Capture original provenance before applying runtime-derived run bounds
    # so omitted or explicit-null start_time/end_time are never misclassified
    # as user-authored dates (gh#2930). Only pass this override for live
    # models; raw mapping inputs rely on prepared document provenance.
    from ..core.resolution import capture_provenance_from_model  # ruff: ignore[import-outside-top-level]

    orig_provenance = (
        None
        if isinstance(config_obj, Mapping)
        else capture_provenance_from_model(config_obj)
    )
    # Judge the configuration on the period run() would, so both paths reach
    # the same verdict for calendar rules.
    bounded = _with_effective_bounds(
        config_obj,
        *effective_run_bounds(
            config_obj,
            getattr(sim, "_df_forcing", None),
            start_date=start_date,
            end_date=end_date,
            clip_to_forcing=clip_to_forcing,
        ),
    )
    admitted = []
    report = ValidationEngine().validate(
        bounded,
        _admitted_models=admitted,
        mode=mode,
        forcing="off",
        science_fixes="off",
        continue_on_error=True,
        _preserve_resolved_defaults=True,
        _authored_provenance=orig_provenance,
        _saved_states=_saved_states_for_config(
            getattr(sim, "_checkpoint", None), config_obj
        ),
    )
    if not admitted:
        if not isinstance(sim, Mapping) and report.phases:
            disabled_rt = [
                rid
                for rid in RUN_READY_RULE_IDS
                if any(
                    isinstance(rec, Mapping)
                    and rec.get("rule_id") == rid
                    and rec.get("status") == "not_applicable"
                    and rec.get("reason") == "disabled"
                    for phase_rep in report.phases
                    for rec in phase_rep.rule_evaluations
                )
            ]
            if disabled_rt:
                phases = list(report.phases)
                _drop_rule_evaluation_records(phases, disabled_rt)
                missing_rt = missing_run_ready_records(phases, forcing="on")
                if missing_rt:
                    tail = phases[-1]
                    existing = tail.extra.get("rule_evaluations", [])
                    tail.extra["rule_evaluations"] = [
                        *(list(existing) if isinstance(existing, list) else []),
                        *missing_rt,
                    ]
                return ValidationReport(
                    phases=phases,
                    _render_mode=mode,
                    _render_science_fixes="off",
                    _run_ready_checked=False,
                    resolution_report=report.resolution_report,
                )
        return report
    [admitted_obj] = admitted
    # The runtime checks below resolve the run period themselves, so they
    # keep the configuration's own start_time / end_time.
    config_obj = (
        admitted_obj
        if bounded is config_obj
        else _with_control_bounds_of(admitted_obj, config_obj)
    )

    runtime_issues: list[Issue] = []
    runtime_records: list[RuleEvaluationRecord] = []

    recorded_rt: list[Any] = []
    if hasattr(config_obj, "__dict__"):
        config_obj.__dict__["_engine_contract_findings"] = recorded_rt
    try:
        config_obj.validate_for_engine()
    except Exception as exc:
        findings = (
            exc.findings
            if isinstance(exc, StructuredRuleError)
            else tuple(recorded_rt)
        )
        if findings:
            runtime_issues.extend(
                Issue(
                    phase="C",
                    severity=SEVERITY_ERROR,
                    code=finding.code,
                    message=finding.message,
                    yaml_path=finding.path,
                    site_index=finding.site_index,
                    category=finding.category or "CONFIG_CONSISTENCY",
                    suggested_value=finding.fix if finding.category else None,
                    verdict="needs_input",
                    rule_id=finding.rule_id,
                )
                for finding in findings
            )
        else:
            runtime_issues.append(
                Issue(
                    phase="C",
                    severity=SEVERITY_ERROR,
                    code=_plain_error_code(exc),
                    message=str(exc),
                    category="CONFIG_CONSISTENCY",
                    verdict="needs_input",
                    rule_id="pydantic_model",
                )
            )
    finally:
        if hasattr(config_obj, "__dict__"):
            config_obj.__dict__.pop("_engine_contract_findings", None)

    engine_failed = bool(runtime_issues)
    export_errors: list[CheckpointExportError] = []
    duplicate_gridiv_reported = any(
        issue.rule_id == "site_gridiv_unique" for issue in report.issues
    )
    df_forcing = getattr(sim, "_df_forcing", None)
    if df_forcing is None:
        runtime_records.append(
            RuleEvaluationRecord(
                rule_id="forcing_data", status="blocked", reason="deferred_input"
            )
        )
        runtime_records.append(
            RuleEvaluationRecord(
                rule_id="run_period", status="blocked", reason="deferred_input"
            )
        )
        if getattr(sim, "_checkpoint", None) is not None:
            issues, rec = _check_sim_restart(
                sim,
                config_obj,
                None,
                duplicate_gridiv_reported=duplicate_gridiv_reported,
                export_errors=export_errors,
                missing_forcing_reason="deferred_input",
            )
            runtime_issues.extend(issues)
            runtime_records.append(rec)
        else:
            runtime_records.append(
                RuleEvaluationRecord(
                    rule_id="restart_readiness",
                    status="blocked",
                    reason="deferred_input",
                )
            )
        runtime_records.append(
            RuleEvaluationRecord(
                rule_id="backend_readiness", status="blocked", reason="deferred_input"
            )
        )
        runtime_records = _with_run_rules(
            runtime_issues,
            runtime_records,
            report.phases,
            config_obj,
            [],
            ("blocked", "deferred_input"),
        )
    else:
        df_slice, issues, rec = _check_sim_run_period(
            config_obj,
            df_forcing,
            start_date=start_date,
            end_date=end_date,
            clip_to_forcing=clip_to_forcing,
        )
        runtime_issues.extend(issues)
        runtime_records.append(rec)

        alone = _judge_sim_run(
            config_obj, df_forcing, df_slice, (start_date, end_date), clip_to_forcing
        )
        runtime_records = _with_run_rules(
            runtime_issues, runtime_records, report.phases, config_obj, alone
        )

        # On a cadence failure, record run_period as blocked by the upstream
        # forcing mismatch (superseding the inner forcing="off" record) and do
        # not replace the failure with a check on unsliced data.
        if rec.rule_id != "forcing_data":
            issues, rec = _check_sim_forcing(
                config_obj, df_slice if df_slice is not None else df_forcing
            )
            runtime_issues.extend(issues)
            runtime_records.append(rec)
        else:
            runtime_records.append(
                RuleEvaluationRecord(
                    rule_id="run_period",
                    status="blocked",
                    reason="upstream_failed",
                )
            )

        issues, rec = _check_sim_restart(
            sim,
            config_obj,
            df_slice,
            duplicate_gridiv_reported=duplicate_gridiv_reported,
            export_errors=export_errors,
            missing_forcing_reason="upstream_failed",
        )
        runtime_issues.extend(issues)
        runtime_records.append(rec)

        issues, rec = _probe_backend_readiness(blocking=True)
        runtime_issues.extend(issues)
        runtime_records.append(rec)

    if export_errors and not engine_failed:
        runtime_issues.extend(_export_issues(export_errors[0], report.phases))
    phases = _merge_runtime_phase_records(
        list(report.phases),
        runtime_issues,
        runtime_records,
    )
    return ValidationReport(
        phases=phases,
        _render_mode=mode,
        _render_science_fixes="off",
        resolution_report=report.resolution_report,
    )


_RunCatalogueCacheKey = tuple[
    str, str, str, str, tuple[str, ...], Any
]
_RUN_CATALOGUE_CACHE_MAXSIZE = 256
_RUN_CATALOGUE_CACHE_LOCK = threading.Lock()
_RUN_CATALOGUE_CACHE: OrderedDict[
    _RunCatalogueCacheKey, tuple[str, bool, tuple[str, ...]]
] = OrderedDict()


class _UncacheableConfig(Exception):
    """Raised internally when a live config contains cyclic or unhashable values."""


def _hash_bytes(hasher: hashlib._Hash, tag: bytes, payload: bytes) -> None:
    hasher.update(tag)
    hasher.update(str(len(payload)).encode("ascii"))
    hasher.update(b":")
    hasher.update(payload)
    hasher.update(b";")


def _key_sort_token(key: Any) -> tuple[str, str, str]:
    token: tuple[str, str, str] | None = None
    if key is None:
        token = ("builtins", "NoneType", "")
    elif isinstance(key, Enum):
        token = (type(key).__module__, type(key).__qualname__, repr(key.value))
    elif isinstance(key, bool):
        token = ("builtins", "bool", "1" if key else "0")
    elif isinstance(key, int):
        token = ("builtins", "int", f"{key:032d}" if key >= 0 else f"-{-key:032d}")
    elif isinstance(key, float):
        encoded = "nan" if math.isnan(key) else struct.pack("!d", key).hex()
        token = ("builtins", "float", encoded)
    elif isinstance(key, str):
        token = ("builtins", "str", key)
    elif isinstance(key, bytes):
        token = ("builtins", "bytes", key.hex())
    if token is None:
        raise _UncacheableConfig(f"Unsupported mapping key type: {type(key).__name__}")
    return token


def _hash_primitive_value(hasher: hashlib._Hash, value: Any) -> bool:
    if isinstance(value, np.generic):
        value = value.item()
    handled = True
    if value is None:
        hasher.update(b"N;")
    elif isinstance(value, Enum):
        cls_tag = f"{type(value).__module__}.{type(value).__qualname__}".encode()
        _hash_bytes(hasher, b"E", cls_tag)
        if not _hash_primitive_value(hasher, value.value):
            raise _UncacheableConfig(
                f"Unsupported enum value: {type(value.value).__name__}"
            )
    elif isinstance(value, bool):
        hasher.update(b"B1;" if value else b"B0;")
    elif isinstance(value, int):
        _hash_bytes(hasher, b"I", str(value).encode("ascii"))
    elif isinstance(value, float):
        payload = b"nan" if math.isnan(value) else struct.pack("!d", value)
        _hash_bytes(hasher, b"F", payload)
    elif isinstance(value, str):
        _hash_bytes(hasher, b"S", value.encode())
    elif isinstance(value, (bytes, bytearray)):
        _hash_bytes(hasher, b"Y", bytes(value))
    elif isinstance(value, datetime):
        _hash_bytes(hasher, b"DT", value.isoformat().encode())
    elif isinstance(value, date):
        _hash_bytes(hasher, b"D", value.isoformat().encode())
    elif isinstance(value, PurePath):
        _hash_bytes(hasher, b"P", str(value).encode())
    elif isinstance(value, np.ndarray):
        meta = f"{value.dtype}:{value.shape}".encode("ascii")
        _hash_bytes(hasher, b"NA", meta)
        _hash_bytes(hasher, b"NB", value.tobytes())
    else:
        handled = False
    return handled


def _hash_model_value(
    hasher: hashlib._Hash, model: BaseModel, active: set[int]
) -> None:
    obj_id = id(model)
    if obj_id in active:
        raise _UncacheableConfig("Cyclic BaseModel graph")
    active.add(obj_id)
    try:
        cls_name = f"{type(model).__module__}.{type(model).__qualname__}".encode()
        _hash_bytes(hasher, b"M", cls_name)
        fields_set = sorted(str(name) for name in model.model_fields_set)
        _hash_bytes(hasher, b"FS", "\x00".join(fields_set).encode())

        # Preserve base_dir resolution used by resolve_simulation_parameters().
        yaml_path_attr = model.__dict__.get("_yaml_path")
        if isinstance(yaml_path_attr, (str, Path)) and str(yaml_path_attr).strip():
            base_dir = str(Path(yaml_path_attr).resolve().parent)
            _hash_bytes(hasher, b"BD", base_dir.encode())

        raw_dict = model.__dict__
        for key in sorted(raw_dict):
            if key.startswith("_"):
                continue
            _hash_bytes(hasher, b"K", str(key).encode())
            _hash_config_value(hasher, raw_dict[key], active)

        extras = model.model_extra
        if extras:
            hasher.update(b"EX{")
            _hash_mapping_value(hasher, extras, active)
            hasher.update(b"}")
    finally:
        active.remove(obj_id)


def _hash_mapping_value(
    hasher: hashlib._Hash, mapping: Mapping[Any, Any], active: set[int]
) -> None:
    obj_id = id(mapping)
    if obj_id in active:
        raise _UncacheableConfig("Cyclic mapping graph")
    active.add(obj_id)
    try:
        items = sorted(mapping.items(), key=lambda pair: _key_sort_token(pair[0]))
        _hash_bytes(hasher, b"MAP", str(len(items)).encode("ascii"))
        for key, val in items:
            _hash_config_value(hasher, key, active)
            _hash_config_value(hasher, val, active)
    finally:
        active.remove(obj_id)


def _hash_config_value(
    hasher: hashlib._Hash, value: Any, active: set[int]
) -> None:
    if _hash_primitive_value(hasher, value):
        return
    if isinstance(value, BaseModel):
        _hash_model_value(hasher, value, active)
        return
    if isinstance(value, Mapping):
        _hash_mapping_value(hasher, value, active)
        return
    if isinstance(value, (list, tuple)):
        obj_id = id(value)
        if obj_id in active:
            raise _UncacheableConfig("Cyclic sequence graph")
        active.add(obj_id)
        try:
            tag = b"L" if isinstance(value, list) else b"T"
            _hash_bytes(hasher, tag, str(len(value)).encode("ascii"))
            for item in value:
                _hash_config_value(hasher, item, active)
        finally:
            active.remove(obj_id)
        return
    if isinstance(value, (set, frozenset)):
        obj_id = id(value)
        if obj_id in active:
            raise _UncacheableConfig("Cyclic set graph")
        active.add(obj_id)
        try:
            sub_digests = []
            for item in value:
                sub = hashlib.sha256()
                _hash_config_value(sub, item, active)
                sub_digests.append(sub.digest())
            sub_digests.sort()
            tag = b"SET" if isinstance(value, set) else b"FSET"
            _hash_bytes(hasher, tag, str(len(sub_digests)).encode("ascii"))
            for digest in sub_digests:
                hasher.update(digest)
        finally:
            active.remove(obj_id)
        return
    raise _UncacheableConfig(f"Unsupported configuration value: {type(value).__name__}")


def config_validation_hash(config: SUEWSConfig) -> str | None:
    """Return a deterministic SHA-256 hash of a live ``SUEWSConfig`` state.

    Returns ``None`` when the object graph contains cycles or unsupported
    custom values so callers fall back to uncached validation without risking
    false cache hits.
    """
    hasher = hashlib.sha256()
    try:
        _hash_config_value(hasher, config, set())
    except _UncacheableConfig:
        return None
    return hasher.hexdigest()


def clear_simulation_validation_cache() -> None:
    """Clear the cached ``SUEWSSimulation.run()`` catalogue validation results."""
    with _RUN_CATALOGUE_CACHE_LOCK:
        _RUN_CATALOGUE_CACHE.clear()


def _format_blocking_issue(issue: Issue) -> str:
    label = issue.rule_id or issue.code
    if issue.yaml_path:
        return f"[{label}] {issue.yaml_path}: {issue.message}"
    return f"[{label}] {issue.message}"


def _blocked_input_lines(
    report: ValidationReport, sites: Sequence[Site], saved_states: SavedStates | None
) -> list[str]:
    """Name each input that blocked checks when there is no finding to explain it."""
    paths = dict.fromkeys(
        public_yaml_path(path, rooted=True)
        for record in report.rule_evaluations
        if record.get("status") == "blocked"
        for path in record.get("blocked_by", ())
    )
    # Report paths use site positions, whereas checkpoints use grid IDs.
    by_site = {
        f"sites[{index}]": saved_states.get(site.gridiv)
        for index, site in enumerate(sites)
        if saved_states
    }
    lines = []
    for path in paths:
        if not path:
            continue
        state = by_site.get(path.partition(".")[0])
        found = saved_field(path)
        if state and found:
            surface, field = found
            values = state.get(surface, {}) if surface else state
            if field in values and values[field] is None:
                lines.append(
                    f"The value for {path} is missing from the checkpoint's saved state."
                )
                continue
        lines.append(f"The checks need a usable value for {path} in the configuration.")
    return lines


def _format_run_refusal(verdict: str, blocking_lines: Sequence[str]) -> str:
    count = len(blocking_lines)
    shown = list(blocking_lines[:10])
    extra = count - len(shown)
    noun = "issue" if count == 1 else "issues"
    header = (
        f"Configuration failed validation (verdict={verdict!r}; "
        f"{count} blocking {noun}):"
    )
    body = "\n".join(f"  - {line}" for line in shown)
    if extra > 0:
        body += f"\n  ... and {extra} more blocking issue(s)."
    return f"{header}\n{body}"


def _unwrap_ref_or_value(value: Any) -> Any:
    if hasattr(value, "value"):
        return value.value
    if isinstance(value, Mapping) and "value" in value:
        return value["value"]
    return value


def _depends_on_external_forcing_dates(config: SUEWSConfig) -> bool:
    """Return True when Phase B may read external forcing files for missing dates."""
    model = getattr(config, "model", None)
    control = getattr(model, "control", None) if model is not None else None
    if control is None:
        return False
    start_time = _unwrap_ref_or_value(getattr(control, "start_time", None))
    end_time = _unwrap_ref_or_value(getattr(control, "end_time", None))
    if start_time is not None and end_time is not None:
        return False
    forcing = getattr(control, "forcing", None)
    forcing_source = (
        _unwrap_ref_or_value(getattr(forcing, "file", None))
        if forcing is not None
        else None
    )
    return forcing_source not in (None, "", [])


def _bound_iso_date(value: Any) -> str | None:
    """Return *value* as a ``YYYY-MM-DD`` string, or ``None`` when it is not a date."""
    if value is None:
        return None
    if hasattr(value, "strftime"):
        return value.strftime("%Y-%m-%d")
    try:
        ts = pd.Timestamp(value)
        return None if pd.isna(ts) else ts.strftime("%Y-%m-%d")
    except (TypeError, ValueError):
        return None


def effective_run_bounds(
    config: Any,
    df_forcing: Any,
    *,
    start_date: Any = None,
    end_date: Any = None,
    clip_to_forcing: bool = False,
) -> tuple[str | None, str | None]:
    """Return the calendar bounds the rule catalogue judges a run on.

    Shared by ``SUEWSSimulation.run()`` and ``check_readiness()`` so both
    judge the same period, since calendar rules (daylight saving, day-of-year
    bounds in a leap or non-leap year) depend on its year.

    Parameters
    ----------
    config : SUEWSConfig
        Configuration whose ``model.control.start_time`` / ``end_time`` apply
        where no explicit date is given.
    df_forcing : pandas.DataFrame or None
        Forcing loaded for the run, if any.
    start_date, end_date : optional
        Explicit run bounds, as passed to ``run()``; they override the
        configuration.
    clip_to_forcing : bool, default False
        Whether the run is clipped to the forcing; a clipped run is judged on
        the forcing rows it simulates.

    Returns
    -------
    tuple of (str or None, str or None)
        Start and end as ``YYYY-MM-DD``. ``None`` leaves that bound to the
        configuration. An omitted configuration bound falls back to the first
        or last forcing row. A request the forcing cannot serve is left to the
        run-period check to report.
    """
    from ..._run_period import clipped_period  # ruff: ignore[import-outside-top-level]

    control = getattr(getattr(config, "model", None), "control", None)
    cfg_start = _unwrap_ref_or_value(getattr(control, "start_time", None))
    cfg_end = _unwrap_ref_or_value(getattr(control, "end_time", None))
    eff_start = _bound_iso_date(start_date)
    eff_end = _bound_iso_date(end_date)
    index = getattr(df_forcing, "index", None)
    if index is None or len(index) == 0:
        return eff_start, eff_end
    if eff_start is None and cfg_start is None:
        eff_start = _bound_iso_date(index[0])
    if eff_end is None and cfg_end is None:
        eff_end = _bound_iso_date(index[-1])
    if clip_to_forcing:
        try:
            tstep = int(_unwrap_ref_or_value(control.tstep))
            clipped = clipped_period(
                df_forcing,
                cfg_start if start_date is None else start_date,
                cfg_end if end_date is None else end_date,
                tstep,
            )
        except (AttributeError, TypeError, ValueError):
            clipped = None
        if clipped is not None:
            eff_start = _bound_iso_date(clipped[0]) or eff_start
            eff_end = _bound_iso_date(clipped[1]) or eff_end
    return eff_start, eff_end


def _with_control_bounds_of(config: SUEWSConfig, source: SUEWSConfig) -> SUEWSConfig:
    """Return a copy of *config* carrying *source*'s ``start_time`` / ``end_time``."""
    control = config.model.control
    source_control = source.model.control
    new_control = control.model_copy(
        update={
            "start_time": source_control.start_time,
            "end_time": source_control.end_time,
        }
    )
    new_model = config.model.model_copy(update={"control": new_control})
    new_config = config.model_copy(update={"model": new_model})
    yaml_path = getattr(config, "_yaml_path", None)
    if yaml_path is not None:
        object.__setattr__(new_config, "_yaml_path", yaml_path)
    return new_config


def _with_effective_bounds(
    config: SUEWSConfig,
    effective_start_time: str | None,
    effective_end_time: str | None,
) -> SUEWSConfig:
    """Return *config* (or a shallow copy) with effective run bounds applied."""
    if effective_start_time is None and effective_end_time is None:
        return config
    model = getattr(config, "model", None)
    control = getattr(model, "control", None) if model is not None else None
    if control is None or not hasattr(control, "model_copy"):
        return config
    updates: dict[str, Any] = {}
    if effective_start_time is not None:
        current_start = _unwrap_ref_or_value(getattr(control, "start_time", None))
        if current_start != effective_start_time:
            updates["start_time"] = effective_start_time
    if effective_end_time is not None:
        current_end = _unwrap_ref_or_value(getattr(control, "end_time", None))
        if current_end != effective_end_time:
            updates["end_time"] = effective_end_time
    if not updates:
        return config
    new_control = control.model_copy(update=updates)
    new_model = model.model_copy(update={"control": new_control})
    new_config = config.model_copy(update={"model": new_model})
    from ..core import exit_gate  # ruff: ignore[import-outside-top-level]

    exit_gate.set_admission(new_config, exit_gate.admission(config))
    yaml_path = getattr(config, "_yaml_path", None)
    if yaml_path is not None:
        object.__setattr__(new_config, "_yaml_path", yaml_path)
    return new_config


def validate_simulation_config_catalogue(
    config: SUEWSConfig,
    *,
    mode: str = "dev",
    effective_start_time: str | None = None,
    effective_end_time: str | None = None,
    checkpoint: Any = None,
) -> None:
    """Validate *config* against the ``config_runnable`` rule catalogue for ``run()``.

    Acts on the same ``config_runnable`` verdict as ``validate_config`` (with
    resolved Pydantic defaults preserved to match ``SUEWSSimulation.check_readiness``),
    blocks only on blocking issues, and caches verdicts by configuration content hash
    when validation does not depend on external forcing files for missing run bounds.

    When *effective_start_time* or *effective_end_time* is supplied (for example
    from ``SUEWSSimulation.run()`` arguments or a runtime forcing DataFrame loaded
    via ``update_forcing()``), those bounds override omitted or superseded
    ``model.control.start_time``/``end_time`` values during validation and enter
    the cache key so stale on-disk forcing files cannot override runtime forcing.

    With a *checkpoint* that fits, the saved starting values are judged in place
    of the configuration's own, and enter the cache key.
    """
    from ..core import exit_gate  # ruff: ignore[import-outside-top-level]
    from ..core.resolution import (  # ruff: ignore[import-outside-top-level]
        capture_provenance_from_model,
        resolution_registry_signature,
    )
    from .engine import ValidationEngine  # ruff: ignore[import-outside-top-level]

    if exit_gate.admission(config) == exit_gate.ADMISSION_UNCHECKED:
        return

    mode_norm = str(mode).lower()
    orig_provenance = capture_provenance_from_model(config)
    effective_config = _with_effective_bounds(
        config, effective_start_time, effective_end_time
    )
    saved_states = _saved_states_for_config(checkpoint, config, for_run=True)
    if _depends_on_external_forcing_dates(effective_config):
        cache_key = None
    else:
        orig_hash = config_validation_hash(config)
        eff_hash = (
            orig_hash
            if effective_config is config
            else config_validation_hash(effective_config)
        )
        cache_key = (
            (
                orig_hash,
                eff_hash,
                mode_norm,
                exit_gate.admission(effective_config),
                resolution_registry_signature(),
                rules_decide(),
                (
                    orig_provenance.user_set_paths,
                    orig_provenance.explicit_null_paths,
                    orig_provenance.authored_default_paths,
                    orig_provenance.container_paths,
                    orig_provenance.metadata_only_paths,
                ),
                repr(saved_states),
            )
            if orig_hash is not None and eff_hash is not None
            else None
        )

    if cache_key is not None:
        with _RUN_CATALOGUE_CACHE_LOCK:
            cached = _RUN_CATALOGUE_CACHE.get(cache_key)
            if cached is not None:
                _RUN_CATALOGUE_CACHE.move_to_end(cache_key)
        if cached is not None:
            verdict, is_runnable, blocking_lines = cached
            if not is_runnable:
                raise ValueError(_format_run_refusal(verdict, blocking_lines))
            return

    report = ValidationEngine().validate(
        effective_config,
        mode=mode_norm,
        forcing="off",
        science_fixes="off",
        continue_on_error=True,
        _preserve_resolved_defaults=True,
        _authored_provenance=orig_provenance,
        _saved_states=saved_states,
    )
    verdict = report.verdict
    is_runnable = report.is_config_runnable
    blocking_lines: tuple[str, ...] = ()
    if not is_runnable:
        blocking_errors, _ = report.partition_findings()
        lines = [_format_blocking_issue(issue) for issue in blocking_errors]
        if not lines and saved_states is not None and not saved_states:
            # Only the starting values are unknown: the state cannot be used,
            # and the restart check of the run says why.
            return
        if not lines:
            if report.incomplete_rules:
                lines = [
                    "incomplete validation rules: "
                    + ", ".join(report.incomplete_rules)
                ]
            else:
                lines = _blocked_input_lines(report, config.sites, saved_states) or [
                    f"validation verdict: {verdict}"
                ]
        blocking_lines = tuple(lines)

    if cache_key is not None and verdict != "incomplete":
        with _RUN_CATALOGUE_CACHE_LOCK:
            _RUN_CATALOGUE_CACHE[cache_key] = (verdict, is_runnable, blocking_lines)
            _RUN_CATALOGUE_CACHE.move_to_end(cache_key)
            while len(_RUN_CATALOGUE_CACHE) > _RUN_CATALOGUE_CACHE_MAXSIZE:
                _RUN_CATALOGUE_CACHE.popitem(last=False)

    if not is_runnable:
        raise ValueError(_format_run_refusal(verdict, blocking_lines))
