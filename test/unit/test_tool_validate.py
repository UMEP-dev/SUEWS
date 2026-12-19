"""Unit tests for the ``validate_config`` MCP tool.

Real-CLI integration coverage lives in ``test/mcp/test_tool_validate_cli.py``
so it runs in the wheel-backed ``native`` lane with ``suews`` installed.
"""

from __future__ import annotations

import json
from pathlib import Path
import subprocess

import pytest

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-API", "C-ERROR")]


def test_returns_envelope_from_subprocess(
    monkeypatch: pytest.MonkeyPatch, tmp_path: Path
) -> None:
    from suews_mcp.tools import validate_config

    config = tmp_path / "config.yml"
    config.write_text("x: 1", encoding="utf-8")

    envelope = {
        "status": "success",
        "data": {
            "files": [
                {
                    "file": str(config),
                    "valid": True,
                    "error_count": 0,
                    "verdict": "config_runnable",
                    "findings": [],
                    "rule_evaluations": [
                        {
                            "rule_id": "pydantic_model",
                            "status": "completed",
                            "verdict": None,
                            "blocks": False,
                            "issue_count": 0,
                            "error": None,
                        }
                    ],
                }
            ],
            "is_valid": True,
            "verdict": "config_runnable",
            "schema_version": None,
        },
        "errors": [],
        "warnings": [],
        "meta": {"command": "suews validate --dry-run --format json config.yml"},
    }

    captured: dict = {}

    def fake_run(cmd, **_kwargs):
        captured["cmd"] = cmd
        assert cmd[0].lower().endswith(("suews", "suews.exe"))
        assert cmd[1] == "validate"
        return subprocess.CompletedProcess(
            args=cmd, returncode=0, stdout=json.dumps(envelope), stderr=""
        )

    monkeypatch.setattr(subprocess, "run", fake_run)
    result = validate_config(str(config), project_root=str(tmp_path))
    assert result == envelope
    # `suews validate` envelope path requires --dry-run BEFORE the file
    # because [FILES]... is a greedy variadic; lock that contract in.
    assert "--dry-run" in captured["cmd"]
    assert "--format" in captured["cmd"]
    dry_run_idx = captured["cmd"].index("--dry-run")
    file_idx = captured["cmd"].index(str(config))
    assert dry_run_idx < file_idx


def test_sandbox_violation_returns_error_envelope(tmp_path: Path) -> None:
    from suews_mcp.tools import validate_config

    (tmp_path / "case").mkdir()
    result = validate_config("/etc/passwd", project_root=str(tmp_path / "case"))
    assert result["status"] == "error"
    assert any("outside the project root" in str(e) for e in result["errors"])


def test_executable_missing_returns_error_envelope(
    monkeypatch: pytest.MonkeyPatch, tmp_path: Path
) -> None:
    from suews_mcp.tools import validate_config

    config = tmp_path / "config.yml"
    config.write_text("x: 1", encoding="utf-8")

    def fake_run(cmd, **_kwargs):
        raise FileNotFoundError(cmd[0])

    monkeypatch.setattr(subprocess, "run", fake_run)
    result = validate_config(str(config), project_root=str(tmp_path))
    assert result["status"] == "error"
