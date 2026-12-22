"""Unit tests for the ``validate_config`` MCP tool.

Real-CLI integration coverage lives in ``test/mcp/test_tool_validate_cli.py``
so it runs in the wheel-backed ``native`` lane with ``suews`` installed.
"""

from __future__ import annotations

import json
from pathlib import Path
import subprocess
import sys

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
        "data": {"errors": [], "warnings": [], "schema_version": "2026.5.dev5"},
        "errors": [],
        "warnings": [],
        "meta": {"command": "suews validate config.yml --format json"},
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


def _record_cli(monkeypatch: pytest.MonkeyPatch) -> list:
    calls: list = []

    original_run = subprocess.run

    def fake_run(cmd, **kwargs):
        if cmd[0] == "git":  # Provenance for a tool-side error envelope.
            return original_run(cmd, **kwargs)
        calls.append(cmd)
        return subprocess.CompletedProcess(
            args=cmd, returncode=1, stdout=json.dumps({"status": "error"}), stderr=""
        )

    monkeypatch.setattr(subprocess, "run", fake_run)
    return calls


@pytest.mark.parametrize(
    "content",
    [None, b"name: \xff\n", b"", b"model: [1, 2]\n", b"model:\n  control: 3\n"],
    ids=["missing", "not-utf8", "empty", "model-not-mapping", "control-not-mapping"],
)
def test_a_document_problem_is_left_to_the_command(
    monkeypatch: pytest.MonkeyPatch, tmp_path: Path, content: bytes | None
) -> None:
    """The command reports these in its own envelope (gh#2874)."""
    from suews_mcp.tools import validate_config

    config = tmp_path / "config.yml"
    if content is not None:
        config.write_bytes(content)
    calls = _record_cli(monkeypatch)

    result = validate_config(str(config), project_root=str(tmp_path))

    assert result == {"status": "error"}
    assert [cmd[-1] for cmd in calls] == [str(config)]


@pytest.mark.parametrize(
    "content",
    [
        b"model:\n  control:\n    forcing:\n      file: ../outside.txt\n",
        b"model:\n  control:\n    forcing_file: ../outside.txt\n",
    ],
    ids=["forcing-file", "flat-spelling"],
)
def test_a_reference_outside_the_root_is_still_refused(
    monkeypatch: pytest.MonkeyPatch, tmp_path: Path, content: bytes
) -> None:
    from suews_mcp.tools import validate_config

    project = tmp_path / "project"
    project.mkdir()
    (tmp_path / "outside.txt").touch()
    (project / "config.yml").write_bytes(content)
    calls = _record_cli(monkeypatch)

    result = validate_config("config.yml", project_root=str(project))

    assert result["status"] == "error"
    assert any("outside the project root" in str(e) for e in result["errors"])
    assert calls == []


def test_counter_example_cx11_outside_is_refused_a_directory_is_left_to_the_command(
    monkeypatch: pytest.MonkeyPatch, tmp_path: Path
) -> None:
    """CX11: ``../outside.yml`` is a tool error and runs no command (no report);
    a directory ``dir.yml`` inside the project goes to the command, which reports
    it as ``read_error``."""
    from suews_mcp.tools import validate_config  # ruff: ignore[import-outside-top-level]

    project = tmp_path / "project"
    project.mkdir()
    (tmp_path / "outside.yml").write_text("model: {}\n", encoding="utf-8")
    (project / "dir.yml").mkdir()
    calls = _record_cli(monkeypatch)

    outside = validate_config("../outside.yml", project_root=str(project))

    assert outside["status"] == "error"
    assert any("outside the project root" in str(e) for e in outside["errors"])
    assert calls == []

    inside = validate_config("dir.yml", project_root=str(project))

    assert inside == {"status": "error"}  # The command's own envelope.
    assert [cmd[-1] for cmd in calls] == [str(project / "dir.yml")]


def test_a_link_is_passed_on_under_its_own_name(
    monkeypatch: pytest.MonkeyPatch, tmp_path: Path
) -> None:
    """The command judges the link's own name; a link out of the project is refused."""
    from suews_mcp.tools import validate_config  # ruff: ignore[import-outside-top-level]

    project = tmp_path / "project"
    project.mkdir()
    (project / "config.txt").write_text("model: {}\n", encoding="utf-8")
    (tmp_path / "outside.yml").write_text("model: {}\n", encoding="utf-8")
    links = {"named.yml": "config.txt", "ghost.yml": "none.yml", "out.yml": "../outside.yml"}
    for name, target in links.items():
        try:
            (project / name).symlink_to(target)
        except OSError:
            pytest.skip("this account cannot create symbolic links")
    calls = _record_cli(monkeypatch)

    for name in ("named.yml", "ghost.yml"):
        assert validate_config(name, project_root=str(project)) == {"status": "error"}
    refused = validate_config("out.yml", project_root=str(project))

    assert [Path(cmd[-1]).name for cmd in calls] == ["named.yml", "ghost.yml"]
    assert any("outside the project root" in str(e) for e in refused["errors"])


@pytest.mark.skipif(sys.platform == "win32", reason="read permission cannot be removed")
def test_counter_example_cx4_a_file_without_read_permission_is_left_to_the_command(
    monkeypatch: pytest.MonkeyPatch, tmp_path: Path
) -> None:
    """CX4 on the MCP tool: ``chmod 000 config.yml`` reaches the command, which
    reports it as ``read_error``; the tool does not refuse it."""
    from suews_mcp.tools import validate_config  # ruff: ignore[import-outside-top-level]

    config = tmp_path / "config.yml"
    config.write_text("model: {}\n", encoding="utf-8")
    config.chmod(0)
    calls = _record_cli(monkeypatch)
    try:
        try:
            config.read_bytes()
        except PermissionError:
            pass
        else:
            pytest.skip("this account can read a file without read permission")

        result = validate_config("config.yml", project_root=str(tmp_path))
    finally:
        config.chmod(0o644)

    assert result == {"status": "error"}  # The command's own envelope.
    assert [cmd[-1] for cmd in calls] == [str(config)]
