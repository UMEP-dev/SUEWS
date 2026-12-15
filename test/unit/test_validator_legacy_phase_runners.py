"""Contract tests confirming phase-era validator interfaces are removed (#2624).

Verifies that:
- ``-p``/``--pipeline`` is rejected by ``suews validate`` (exit code 2);
- ``pipeline=`` is rejected by ``validate_config`` / ``ValidationEngine.validate``
  / ``validate_for_publication`` / ``run_pipeline`` (``TypeError``);
- ``run_phase_a``, ``run_phase_b``, ``run_phase_c``, ``LEGACY_CODE_ALIASES``,
  ``resolve_legacy_code``, ``warn_legacy_phase_deprecation``,
  ``render_phase_compat_report``, ``render_phase_compat_dict``,
  ``LEGACY_PHASE_DEPRECATION_MESSAGE``, ``PHASE_FAILURE_ERROR_CODES``,
  ``JSONOutput.phase_result``, and ``_format_phase_output`` are removed;
- JSON outputs from ``ValidationReport.to_dict()``, ``Issue.to_dict()``,
  ``PhaseReport.to_dict()``, ``suews validate --format json``, and
  ``suews validate --dry-run --format json`` contain no ``phase``, ``phases``,
  ``phases_run``, or ``legacy_code`` keys.
"""

from __future__ import annotations

from importlib.resources import files
import json
from pathlib import Path
from typing import Any

from click.testing import CliRunner
import pytest
import yaml

import supy
from supy.cmd import json_output, validate_config as validate_cmd
from supy.data_model import validation
from supy.data_model.validation.engine import ValidationEngine, validate_for_publication
from supy.data_model.validation.pipeline import (
    orchestrator,
    renderers,
    report_schema,
)
from supy.data_model.validation.pipeline.report_schema import (
    Issue,
    PhaseReport,
    SEVERITY_ERROR,
    ValidationReport,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-ERROR"),
]


def _sample_dict() -> dict:
    text = (files("supy") / "sample_data" / "sample_config.yml").read_text(
        encoding="utf-8"
    )
    return yaml.safe_load(text)


def _write_case(dest: Path, data: dict) -> Path:
    dest.mkdir(parents=True, exist_ok=True)
    for item in (files("supy") / "sample_data").iterdir():
        if item.is_file():
            (dest / item.name).write_bytes(item.read_bytes())
    cfg = dest / "sample_config.yml"
    cfg.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")
    return cfg


def _collect_keys(obj: Any) -> set[str]:
    keys: set[str] = set()
    if isinstance(obj, dict):
        for k, v in obj.items():
            keys.add(str(k))
            keys.update(_collect_keys(v))
    elif isinstance(obj, list):
        for item in obj:
            keys.update(_collect_keys(item))
    return keys


def test_phase_era_symbols_are_not_exported() -> None:
    """Removed phase runners, legacy aliases, and compat renderers are absent."""
    for name in (
        "run_phase_a",
        "run_phase_b",
        "run_phase_c",
        "setup_output_paths",
        "LEGACY_CODE_ALIASES",
        "resolve_legacy_code",
        "LEGACY_PHASE_DEPRECATION_MESSAGE",
        "PHASE_FAILURE_ERROR_CODES",
        "warn_legacy_phase_deprecation",
        "render_phase_compat_report",
        "render_phase_compat_dict",
    ):
        assert not hasattr(validation, name), f"validation still exports {name}"

    for name in (
        "run_phase_a",
        "run_phase_b",
        "run_phase_c",
        "setup_output_paths",
        "VALID_PIPELINES",
    ):
        assert not hasattr(orchestrator, name), f"orchestrator still exports {name}"

    for name in ("LEGACY_CODE_ALIASES", "resolve_legacy_code"):
        assert not hasattr(report_schema, name), f"report_schema still exports {name}"

    for name in (
        "LEGACY_PHASE_DEPRECATION_MESSAGE",
        "PHASE_FAILURE_ERROR_CODES",
        "warn_legacy_phase_deprecation",
        "render_phase_compat_report",
        "render_phase_compat_dict",
    ):
        assert not hasattr(renderers, name), f"renderers still exports {name}"

    for name in ("PHASE_A_FAILED", "PHASE_B_FAILED", "PHASE_C_FAILED"):
        assert not hasattr(json_output.ErrorCode, name), (
            f"ErrorCode still defines deprecated {name}"
        )
    assert json_output.ErrorCode.PROCESSING_ERROR.value == 3004
    assert not hasattr(json_output.JSONOutput, "phase_result")
    assert not hasattr(validate_cmd, "_format_phase_output")


def test_python_apis_reject_pipeline_keyword(tmp_path: Path) -> None:
    """Python validation entry points reject the removed ``pipeline=`` argument."""
    cfg = _write_case(tmp_path / "case", _sample_dict())
    with pytest.raises(TypeError, match="pipeline"):
        supy.validate_config(str(cfg), pipeline="ABC")  # type: ignore[call-arg]
    with pytest.raises(TypeError, match="pipeline"):
        ValidationEngine().validate(str(cfg), pipeline="A")  # type: ignore[call-arg]
    with pytest.raises(TypeError, match="pipeline"):
        validate_for_publication(str(cfg), pipeline="C")  # type: ignore[call-arg]
    with pytest.raises(TypeError, match="pipeline"):
        orchestrator.run_pipeline(str(cfg), pipeline="ABC")  # type: ignore[call-arg]


@pytest.mark.parametrize("flag", ["-p", "--pipeline"])
def test_cli_rejects_pipeline_flag(tmp_path: Path, flag: str) -> None:
    """``suews validate`` rejects ``-p`` and ``--pipeline`` with Click usage error."""
    cfg = _write_case(tmp_path / "case", _sample_dict())
    result = CliRunner().invoke(
        validate_cmd.cli, [flag, "A", "--dry-run", str(cfg)]
    )
    assert result.exit_code == 2
    assert "No such option" in result.output


def test_issue_and_report_json_omit_phase_and_legacy_code_keys(tmp_path: Path) -> None:
    """Structured JSON outputs contain no phase, phases, phases_run, or legacy_code."""
    forbidden = {"phase", "phases", "phases_run", "legacy_code"}

    issue = Issue(
        phase="B",
        severity=SEVERITY_ERROR,
        code="B.PHYSICS.TEST",
        message="example",
        rule_id="example_rule",
    )
    assert not hasattr(issue, "legacy_code")
    assert not hasattr(issue, "raw_code")
    assert not hasattr(issue, "matches_code")
    assert not (_collect_keys(issue.to_dict()) & forbidden)

    pr = PhaseReport(phase="B", issues=[issue])
    assert not (_collect_keys(pr.to_dict()) & forbidden)

    vr = ValidationReport(phases=[pr])
    assert not (_collect_keys(vr.to_dict()) & forbidden)

    data = _sample_dict()
    data["sites"][0]["properties"]["land_cover"]["paved"]["sfr"]["value"] = 0.99
    cfg = _write_case(tmp_path / "bad", data)

    dry = CliRunner().invoke(
        validate_cmd.cli, ["--dry-run", "--format", "json", str(cfg)]
    )
    assert dry.exit_code == 1
    dry_payload = json.loads(dry.stdout)
    assert not (_collect_keys(dry_payload) & forbidden)

    pub = CliRunner().invoke(
        validate_cmd.cli, ["--forcing", "off", "--format", "json", str(cfg)]
    )
    assert pub.exit_code == 1
    pub_payload = json.loads(pub.stdout)
    assert not (_collect_keys(pub_payload) & forbidden)
