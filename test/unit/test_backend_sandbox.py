"""Unit tests for ``suews_mcp.backend.sandbox.ProjectRoot``."""

from __future__ import annotations

from pathlib import Path

import pytest
from suews_mcp.backend.sandbox import ProjectRoot, SUEWSMCPSandboxError

from supy.data_model.core import field_names

pytestmark = [
    pytest.mark.unit,
    pytest.mark.os_compat,
    pytest.mark.contract("C-ERROR"),
]


def test_resolves_relative_path_under_root(tmp_path: Path) -> None:
    (tmp_path / "case01").mkdir()
    (tmp_path / "case01" / "config.yml").write_text("x: 1", encoding="utf-8")

    root = ProjectRoot(tmp_path)
    resolved = root.resolve("case01/config.yml")
    assert resolved == (tmp_path / "case01" / "config.yml").resolve()


def test_resolves_absolute_path_under_root(tmp_path: Path) -> None:
    config = tmp_path / "case01" / "config.yml"
    config.parent.mkdir()
    config.write_text("x: 1", encoding="utf-8")

    root = ProjectRoot(tmp_path)
    assert root.resolve(str(config)) == config.resolve()


def test_rejects_path_above_root(tmp_path: Path) -> None:
    (tmp_path / "case01").mkdir()
    root = ProjectRoot(tmp_path / "case01")

    with pytest.raises(SUEWSMCPSandboxError, match="outside the project root"):
        root.resolve("../../etc/passwd")


def test_rejects_unrelated_absolute_path(tmp_path: Path) -> None:
    (tmp_path / "case01").mkdir()
    root = ProjectRoot(tmp_path / "case01")

    with pytest.raises(SUEWSMCPSandboxError):
        root.resolve("/etc/passwd")


def test_root_property_is_absolute(tmp_path: Path) -> None:
    root = ProjectRoot(tmp_path)
    assert root.root.is_absolute()


def test_default_root_from_env(monkeypatch: pytest.MonkeyPatch, tmp_path: Path) -> None:
    monkeypatch.setenv("SUEWS_MCP_PROJECT_ROOT", str(tmp_path))
    root = ProjectRoot()
    assert root.root == tmp_path.resolve()


def test_rejection_message_names_root_and_flag(tmp_path: Path) -> None:
    """Sandbox rejection must surface both the configured root and the
    flag/env-var that controls it (gh#1405). Without this, users
    debugging a "wrong root" launch (server inheriting a Conductor temp
    cwd because no ``--root`` was passed) cannot see why a
    workspace-absolute path is being rejected.
    """
    (tmp_path / "case01").mkdir()
    root = ProjectRoot(tmp_path / "case01")

    with pytest.raises(SUEWSMCPSandboxError) as excinfo:
        root.resolve("/etc/passwd")

    msg = str(excinfo.value)
    assert "outside the project root" in msg
    assert "--root" in msg, "error must name the --root flag for self-correction"
    assert "SUEWS_MCP_PROJECT_ROOT" in msg, "error must name the env var fallback"


def test_requested_root_cannot_escape_session_root(
    monkeypatch: pytest.MonkeyPatch, tmp_path: Path
) -> None:
    session_root = tmp_path / "session"
    session_root.mkdir()
    monkeypatch.setenv("SUEWS_MCP_PROJECT_ROOT", str(session_root))

    root = ProjectRoot("/")
    assert root.root == session_root.resolve()


def test_config_check_works_when_supy_has_no_spellings_of(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    project = tmp_path / "project"
    project.mkdir()
    root = ProjectRoot(project)
    config = project / "config.yml"
    # Loads the converter of this supy, which itself needs the function.
    config.write_text("model: {}\n", encoding="utf-8")
    root.check_config(config)
    monkeypatch.delattr(field_names, "spellings_of")
    (project / "forcing.txt").touch()
    (tmp_path / "outside.txt").touch()
    for key in ("forcing_file", "forcing:\n      file"):
        config.write_text(f"model:\n  control:\n    {key}: forcing.txt\n", encoding="utf-8")
        root.check_config(config)
        config.write_text(f"model:\n  control:\n    {key}: ../outside.txt\n", encoding="utf-8")
        with pytest.raises(SUEWSMCPSandboxError, match="outside the project root"):
            root.check_config(config)


@pytest.mark.parametrize(
    "content",
    [b"name: \xff\n", b"", b"model: [1, 2]\n"],
    ids=["not-utf8", "empty", "model-not-mapping"],
)
def test_check_config_defers_document_errors_only_when_asked(
    tmp_path: Path, content: bytes
) -> None:
    root = ProjectRoot(tmp_path)
    config = tmp_path / "config.yml"
    config.write_bytes(content)

    root.check_config(config, defer_document_errors=True)
    with pytest.raises(SUEWSMCPSandboxError, match="Cannot preflight config"):
        root.check_config(config)


def test_check_config_never_defers_confinement(tmp_path: Path) -> None:
    project = tmp_path / "project"
    project.mkdir()
    (tmp_path / "outside.txt").touch()
    config = project / "config.yml"
    config.write_text(
        "model:\n  control:\n    forcing:\n      file: ../outside.txt\n",
        encoding="utf-8",
    )

    with pytest.raises(SUEWSMCPSandboxError, match="outside the project root"):
        ProjectRoot(project).check_config(config, defer_document_errors=True)


def test_check_config_never_defers_an_unsafe_document(tmp_path: Path) -> None:
    config = tmp_path / "config.yml"
    config.write_text(
        "model:\n  control:\n    forcing:\n      file: a\n      file: b\n",
        encoding="utf-8",
    )

    with pytest.raises(SUEWSMCPSandboxError, match="duplicate key"):
        ProjectRoot(tmp_path).check_config(config, defer_document_errors=True)
