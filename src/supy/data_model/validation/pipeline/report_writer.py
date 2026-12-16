"""Centralised report I/O utilities for validation pipeline output."""

from __future__ import annotations

from collections.abc import Iterable
from dataclasses import dataclass
from pathlib import Path
from typing import TYPE_CHECKING, Union

if TYPE_CHECKING:
    from .report_schema import PhaseReport

PathLike = Union[str, Path]

# Header line written when validation ended before every check had run
# (``--stop-on-error``, or a file that could not be read). The check that
# reported the error still finishes, so the line does not claim validation
# stopped at the error itself. Reports name no validation stage (gh#2872).
STOPPED_EARLY_LINE = (
    "# Validation stopped after a check reported an error; later checks did not run."
)
# Header prefix of the stage-named line earlier releases wrote; stripped from
# any report that still carries it.
STOPPING_PHASE_PREFIX = "# Validation stopped at:"


@dataclass(frozen=True)
class ValidationReportWriter:
    """Centralised report writer with consistent encoding and newlines."""

    encoding: str = "utf-8"
    newline: str = "\n"

    def write(self, filepath: PathLike, content: str) -> None:
        """Write report content with consistent encoding and line endings."""
        path = Path(filepath)
        with path.open("w", encoding=self.encoding, newline=self.newline) as handle:
            handle.write(content)

    def read(self, filepath: PathLike) -> str:
        """Read report content with consistent encoding."""
        path = Path(filepath)
        with path.open("r", encoding=self.encoding, errors="replace") as handle:
            return handle.read()


REPORT_WRITER = ValidationReportWriter()


def format_report_stopping_phase(
    content: str, phase_reports: Iterable[PhaseReport]
) -> str:
    """Remove any stage-named stopping line from a text-report header.

    Reports no longer name a validation stage (gh#2872); whether validation
    stopped early is stated by the renderer from the whole report. The
    ``phase_reports`` argument is kept for the existing callers.
    """
    del phase_reports
    lines = content.splitlines(keepends=True)
    return "".join(
        line
        for line in lines
        if not line.rstrip("\r\n").startswith(STOPPING_PHASE_PREFIX)
    )


def sync_text_report_stopping_phase(
    report_path: PathLike, phase_reports: Iterable[PhaseReport]
) -> None:
    """Remove the stage-named stopping line from an existing text report.

    Report I/O must not change validation exit behaviour. Missing or
    unwritable reports remain the responsibility of the existing pipeline
    diagnostics.
    """
    path = Path(report_path)
    if not path.exists():
        return

    try:
        content = REPORT_WRITER.read(path)
        updated = format_report_stopping_phase(content, phase_reports)
        if updated != content:
            REPORT_WRITER.write(path, updated)
    except OSError:
        return
