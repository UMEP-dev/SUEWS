"""Standard JSON envelope for SUEWS unified CLI output.

Every ``suews`` subcommand emits this envelope. Every MCP tool consumes it.
The shape is fixed::

    {
        "status": "success" | "warning" | "error",
        "data": <command-specific payload>,
        "errors": [{"message": str, ...}, ...],
        "warnings": [str | {...}, ...],
        "meta": {
            "schema_version": str,
            "suews_version": str,
            "supy_version": str,
            "git_commit": str | null,
            "command": str,
            "started_at": str,  # ISO 8601 with trailing Z
            "ended_at": str,
        }
    }

Status rules:
- ``"success"`` if no errors and no warnings.
- ``"warning"`` if no errors but warnings present.
- ``"error"`` if any errors present.

This module is the single contract; never branch the shape per subcommand.
"""

from __future__ import annotations

import json
import logging
import subprocess
import sys
from contextlib import contextmanager
from datetime import datetime, timezone
from pathlib import Path
from typing import Any, IO, Iterator, Optional, Sequence, Union

EXIT_OK = 0
EXIT_USER_ERROR = 1
EXIT_SCHEMA_ERROR = 2
EXIT_RUN_FAILURE = 3
EXIT_ENV_ERROR = 4


@contextmanager
def silent_supy_logger() -> "Iterator[None]":
    """Suppress ``SuPy`` console log output for the duration of a JSON command.

    The default ``SuPy`` logger console handler writes to ``sys.stdout`` (see
    ``supy/_env.py``). For commands that emit the canonical Envelope on
    stdout, those log lines would otherwise contaminate the JSON stream
    and break ``jq`` / MCP / Skill consumers. Wrap the work that
    triggers logging in this context manager whenever ``--format json``
    is active.

    Importing ``supy._env`` up front ensures its console handler binds to the
    real ``sys.stdout`` (before any caller-side ``redirect_stdout``) and cannot
    lazily reset the logger level mid-block. Raising the level on non-file
    stream handlers rather than disabling the logger keeps opt-in file logging
    (``SUPY_LOGFILE`` / ``enable_file_logging``) intact while silencing every
    console record including ``ERROR`` and ``CRITICAL``.
    """
    from .. import _env  # ruff: ignore[import-outside-top-level]

    logger = _env.logger_supy
    saved_handlers: list[tuple[logging.Handler, int]] = []
    for handler in logger.handlers:
        if isinstance(handler, logging.StreamHandler) and not isinstance(
            handler, logging.FileHandler
        ):
            saved_handlers.append((handler, handler.level))
            handler.setLevel(logging.CRITICAL + 1)
    try:
        yield
    finally:
        for handler, prev_level in saved_handlers:
            handler.setLevel(prev_level)


def _now_iso() -> str:
    """Return current UTC time as ISO 8601 with trailing ``Z``."""
    return (
        datetime.now(timezone.utc).replace(microsecond=0).isoformat().replace("+00:00", "Z")
    )


def _git_commit() -> Optional[str]:
    """Return the current git commit short hash, or ``None`` if unavailable.

    Looks up the repository the supy package was installed from. For
    wheel installs without a ``.git`` directory, falls back to
    ``supy._version_scm.__commit_hash__`` which ``get_ver_git.py``
    bakes in at build time (gh#1401).
    """
    try:
        import supy

        path_pkg = Path(supy.__file__).resolve().parent
    except Exception:
        path_pkg = None

    if path_pkg is not None:
        for candidate in (path_pkg, *path_pkg.parents):
            if (candidate / ".git").exists():
                try:
                    out = subprocess.run(
                        ["git", "-C", str(candidate), "rev-parse", "--short", "HEAD"],
                        check=False,
                        capture_output=True,
                        text=True,
                        timeout=2,
                    )
                except (FileNotFoundError, subprocess.SubprocessError):
                    break
                if out.returncode == 0:
                    sha = out.stdout.strip()
                    if sha:
                        return sha
                break

    # Wheel install fallback: read the build-time commit hash baked into
    # _version_scm.py by get_ver_git.py. ``"unknown"`` is treated as
    # missing so callers see ``null`` rather than the literal string.
    try:
        from supy._version_scm import __commit_hash__ as baked_commit  # type: ignore[attr-defined]
    except (ImportError, AttributeError):
        return None
    if not baked_commit or baked_commit == "unknown":
        return None
    return baked_commit


def _coerce_messages(items: Optional[Sequence[Any]]) -> list:
    """Coerce string entries to ``{"message": str}``; pass dicts through."""
    if not items:
        return []
    out: list = []
    for entry in items:
        if isinstance(entry, str):
            out.append({"message": entry})
        else:
            out.append(entry)
    return out


def _build_meta(command: str, started_at: Optional[str]) -> dict[str, Any]:
    from supy import __version__ as supy_version
    from supy.data_model.configuration.version import CURRENT_SCHEMA_VERSION

    started = started_at or _now_iso()
    return {
        "schema_version": CURRENT_SCHEMA_VERSION,
        "suews_version": supy_version,
        "supy_version": supy_version,
        "git_commit": _git_commit(),
        "command": command,
        "started_at": started,
        "ended_at": _now_iso(),
    }


class Envelope:
    """Canonical JSON envelope for ``suews`` CLI output."""

    __slots__ = ("status", "data", "errors", "warnings", "meta")

    def __init__(
        self,
        status: str,
        data: dict[str, Any],
        errors: list,
        warnings: list,
        meta: dict[str, Any],
    ) -> None:
        self.status = status
        self.data = data
        self.errors = errors
        self.warnings = warnings
        self.meta = meta

    @classmethod
    def success(
        cls,
        data: Optional[dict[str, Any]] = None,
        command: str = "",
        warnings: Optional[Sequence[Any]] = None,
        started_at: Optional[str] = None,
    ) -> "Envelope":
        """Build a success/warning envelope (no errors)."""
        coerced_warnings = _coerce_warnings(warnings)
        status = "warning" if coerced_warnings else "success"
        return cls(
            status=status,
            data=dict(data) if data else {},
            errors=[],
            warnings=coerced_warnings,
            meta=_build_meta(command, started_at),
        )

    @classmethod
    def error(
        cls,
        errors: Sequence[Any],
        command: str = "",
        data: Optional[dict[str, Any]] = None,
        warnings: Optional[Sequence[Any]] = None,
        started_at: Optional[str] = None,
    ) -> "Envelope":
        """Build an error envelope."""
        return cls(
            status="error",
            data=dict(data) if data else {},
            errors=_coerce_messages(errors),
            warnings=_coerce_warnings(warnings),
            meta=_build_meta(command, started_at),
        )

    def to_dict(self) -> dict[str, Any]:
        return {
            "status": self.status,
            "data": self.data,
            "errors": self.errors,
            "warnings": self.warnings,
            "meta": self.meta,
        }

    def to_json(self, indent: int = 2, *, ensure_ascii: bool = False) -> str:
        return json.dumps(self.to_dict(), indent=indent, ensure_ascii=ensure_ascii)

    def emit(
        self, stream: Optional[IO[str]] = None, *, ensure_ascii: bool = False
    ) -> None:
        """Write the envelope as JSON to ``stream`` (default stdout)."""
        text = self.to_json(ensure_ascii=ensure_ascii)
        target = stream if stream is not None else sys.stdout
        try:
            target.write(text)
        except UnicodeEncodeError:
            # Windows CI and some plugin hosts expose stdout with a legacy
            # code page even when the process is writing to a pipe. Keep
            # ``to_json()`` human-readable for UTF-8 streams, but fall back
            # to ASCII escapes at the final write boundary so JSON-emitting
            # commands never crash before producing an envelope.
            target.write(json.dumps(self.to_dict(), indent=2, ensure_ascii=True))
        target.write("\n")
        target.flush()


def _coerce_warnings(items: Optional[Sequence[Any]]) -> list:
    """Warnings keep strings as strings (more lightweight than errors)."""
    if not items:
        return []
    return list(items)
