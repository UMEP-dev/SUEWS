"""Centralised report I/O utilities for validation pipeline output."""

from __future__ import annotations

from dataclasses import dataclass
from pathlib import Path
from typing import Union

PathLike = Union[str, Path]

# Header line written when validation ended before every check had run
# (``--stop-on-error``, or a file that could not be read). The check that
# reported the error still finishes, so the line does not claim validation
# stopped at the error itself. Reports name no validation stage (gh#2872).
STOPPED_EARLY_LINE = (
    "# Validation stopped after a check reported an error; later checks did not run."
)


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
