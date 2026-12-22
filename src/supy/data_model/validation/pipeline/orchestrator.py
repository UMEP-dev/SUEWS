"""Input file check and output publication for SUEWS configuration validation.

The checks themselves run in memory (``validation.engine``). This module
checks that the input file can be read, and writes the updated YAML, the text
report and its JSON sidecar beside the input as one set.
"""

from __future__ import annotations

import os
import errno
import hashlib
import yaml
import shutil
import tempfile
from contextlib import contextmanager
from collections.abc import Iterator, Sequence
from dataclasses import dataclass
from pathlib import Path

from .report_writer import REPORT_WRITER
from .report_schema import PhaseReport


def input_name_error(user_yaml_file: str | Path) -> str | None:
    """Return why *user_yaml_file* is not named as a YAML file, or ``None``."""
    if str(user_yaml_file).lower().endswith((".yml", ".yaml")):
        return None
    return f"Input file must be a YAML file (.yml or .yaml): {user_yaml_file}"


def validate_input_file(user_yaml_file: str, text_out: list[str] | None = None) -> str:
    """Validate input YAML file exists and is readable.

    When *text_out* is given, the whole file is read here and its text
    appended to it, so the caller reads the file once (gh#2671). A file
    that is not valid UTF-8 is then refused here, wherever the bad byte is
    (``UnicodeDecodeError``); reading one character refused it only when the
    bad byte was in the first block read.
    """
    yaml_path = Path(user_yaml_file)
    if not yaml_path.exists():
        raise FileNotFoundError(f"Input file not found: {user_yaml_file}")

    name_error = input_name_error(user_yaml_file)
    if name_error is not None:
        raise ValueError(name_error)

    try:
        with open(user_yaml_file, "r", encoding="utf-8") as f:
            if text_out is None:
                f.read(1)
            else:
                text_out.append(f.read())
    except PermissionError:
        raise PermissionError(f"Cannot read input file: {user_yaml_file}")

    return str(yaml_path.resolve())


def report_json_sidecar(report_file: str | Path) -> Path:
    """Return the structured JSON sidecar path for a text report.

    Assumes the caller's report path uses a single trailing suffix (the
    convention in this pipeline is `report_<config>.txt`); any path is
    coerced via ``Path.with_suffix(".json")``.
    """
    return Path(report_file).with_suffix(".json")


@contextmanager
def _abc_publication_lock(report_path: Path) -> Iterator[None]:
    """Serialise publishers of the same canonical report on this host.

    Keep a stable lock inode in the system temporary directory: unlinking a
    lock file lets existing waiters and new arrivals lock different inodes.
    Match the build lock's native Windows/POSIX support without a dependency.
    """
    identity = os.path.normcase(str(report_path.parent.resolve() / report_path.name))
    digest = hashlib.sha256(os.fsencode(identity)).hexdigest()
    lock_path = Path(tempfile.gettempdir()) / f"suews-validation-{digest}.lock"
    with lock_path.open("a+b") as lock_file:
        if os.name == "nt":
            import msvcrt

            # Windows permits a byte-range lock beyond EOF, including an
            # empty file. No initialising write can race a lock holder.
            lock_file.seek(0)
            while True:
                try:
                    msvcrt.locking(lock_file.fileno(), msvcrt.LK_LOCK, 1)
                    break
                except OSError as exc:
                    if exc.errno != errno.EDEADLK:
                        raise
            try:
                yield
            finally:
                lock_file.seek(0)
                msvcrt.locking(lock_file.fileno(), msvcrt.LK_UNLCK, 1)
        else:
            import fcntl

            fcntl.flock(lock_file.fileno(), fcntl.LOCK_EX)
            try:
                yield
            finally:
                fcntl.flock(lock_file.fileno(), fcntl.LOCK_UN)


def _publish_abc_outputs(
    outputs: dict[Path, Path | None], workspace: Path, report_path: Path
) -> None:
    """Replace the canonical set, restoring previous files on failure.

    Staged source files stay in the invocation directory on failure while
    backups are restored over any partially published destinations. The lock
    covers backups through rollback, so a failed invocation cannot restore
    its backups over a later successful publisher's files.
    """
    with _abc_publication_lock(report_path):
        backups = {}
        for index, destination in enumerate(outputs):
            if destination.is_dir() and not destination.is_symlink():
                raise IsADirectoryError(destination)
            if os.path.lexists(destination):
                backup = workspace / f"previous_{index}"
                shutil.copy2(destination, backup, follow_symlinks=False)
                backups[destination] = backup
        published = []
        try:
            for index, (destination, source) in enumerate(outputs.items()):
                if source is None:
                    published.append(destination)
                    destination.unlink(missing_ok=True)
                else:
                    # Keep the staged evidence even if a later replacement fails.
                    candidate = workspace / f"publish_{index}"
                    shutil.copy2(source, candidate)
                    published.append(destination)
                    os.replace(candidate, destination)
        except BaseException as exc:
            restore_errors: list[tuple[Path, OSError]] = []
            for destination in reversed(published):
                try:
                    if destination in backups:
                        os.replace(backups[destination], destination)
                    else:
                        destination.unlink(missing_ok=True)
                except OSError as restore_exc:
                    # Continue best-effort restoration of remaining outputs
                    # without masking the original publication failure.
                    restore_errors.append((destination, restore_exc))
            if not restore_errors:
                raise
            details = "; ".join(
                f"{destination}: {restore_exc}"
                for destination, restore_exc in restore_errors
            )
            note = f"Rollback failed for {details}"
            exc.add_note(note)
            if isinstance(exc, KeyboardInterrupt):
                # Click reduces a bare interrupt to "Aborted!", which would
                # hide outputs left in an inconsistent state. Carry them, with
                # the retained backups, to the CLI renderer.
                interrupted = ABCPublicationInterrupted(
                    exc,
                    [
                        UnrestoredOutput(
                            destination, str(restore_exc), backups.get(destination)
                        )
                        for destination, restore_exc in restore_errors
                    ],
                    workspace,
                )
                interrupted.add_note(note)
                raise interrupted from exc
            raise


@dataclass(frozen=True)
class UnrestoredOutput:
    """A canonical output that rollback could not return to its prior state."""

    path: Path
    error: str
    backup: Path | None
    """Retained copy of the previous file; None when the output was new."""


class ABCPublicationInterrupted(KeyboardInterrupt):
    """Interrupt during publication whose rollback left outputs unrestored.

    Remains a ``KeyboardInterrupt`` so interrupt semantics (exit status,
    Click's ``Aborted!``) are unchanged; the CLI renders the unrestored outputs
    and the evidence directory before re-raising.
    """

    def __init__(
        self,
        interrupt: BaseException,
        unrestored: list[UnrestoredOutput],
        evidence_dir: Path,
    ):
        names = ", ".join(str(item.path) for item in unrestored)
        reason = str(interrupt) or type(interrupt).__name__
        super().__init__(
            f"Validation interrupted during output publication ({reason}); "
            f"outputs not restored: {names}"
        )
        self.unrestored = unrestored
        self.evidence_dir = evidence_dir


@dataclass
class ABCPipelineResult:
    """Published ABC outcome, kept in memory for race-free CLI rendering."""

    phases: list[PhaseReport]
    report_path: Path
    yaml_path: Path | None
    evidence_dir: Path | None = None
    cleanup_warning: str | None = None

    @property
    def has_errors(self) -> bool:
        """Whether any executed phase rejected the input."""
        return any(phase.has_errors for phase in self.phases)


class ABCOutputError(OSError):
    """Required output failed; phase evidence remains at the stated directory."""

    def __init__(self, error: OSError, evidence_dir: Path):
        # Rollback failures are attached to the publication error as notes;
        # carry them into the message so every renderer names the outputs
        # that were left unrestored.
        notes = [str(note) for note in getattr(error, "__notes__", ())]
        super().__init__("; ".join([str(error), *notes]))
        self.evidence_dir = evidence_dir


def publish_validation_outputs(
    user_yaml_file: str | Path,
    phases: Sequence[PhaseReport],
    document: str | None,
    document_phases: Sequence[str] = (),
    *,
    mode: str = "public",
    science_fixes: str = "suggest",
) -> ABCPipelineResult:
    """Write the outputs of an in-memory validation run beside the input, once.

    Publishes ``report_<stem>.txt``, its JSON sidecar and, when *document* is
    given, ``updated_<name>.yml``. A stale ``updated_<name>.yml`` is removed
    when there is no document to publish. The three files are replaced as one
    set: if any replacement fails, earlier files are restored.

    Parameters
    ----------
    user_yaml_file : str or pathlib.Path
        The configuration that was validated.
    phases : sequence of PhaseReport
        The run's phase reports. Their output paths are set to the published
        files.
    document : str or None
        The updated YAML text, or ``None``.
    document_phases : sequence of str
        The phases that produced a document; their reports name the published
        YAML.
    mode, science_fixes : str
        Rendering options for the text report.

    Returns
    -------
    ABCPipelineResult
        The phases and the published paths. ``evidence_dir`` is set only when
        publication fails and the private workspace is kept.

    Raises
    ------
    ABCOutputError
        If writing or publishing a file fails.
    """
    from .renderers import render_text_report
    from .report_schema import JSON_REPORT_WRITER, ValidationReport

    user_path = Path(user_yaml_file)
    final_yaml = user_path.parent / f"updated_{user_path.name}"
    final_report = user_path.parent / f"report_{user_path.stem}.txt"
    phases = list(phases)
    workspace = Path(
        tempfile.mkdtemp(prefix=".suews-validate-", dir=user_path.parent)
    )
    try:
        staged_yaml = workspace / final_yaml.name
        staged_report = workspace / final_report.name
        if document is not None:
            with open(staged_yaml, "w", encoding="utf-8", newline="\n") as f:
                f.write(document)
        REPORT_WRITER.write(
            staged_report,
            render_text_report(
                ValidationReport(phases=phases),
                mode=mode,
                science_fixes=science_fixes,
            ),
        )
        resolved_input = user_path.resolve()
        for index, report in enumerate(phases):
            report.text_report_path = str(final_report)
            report.json_report_path = str(report_json_sidecar(final_report))
            # Only the first check reads the user's file; later checks read
            # the previous check's document, which is not published.
            if index > 0 or (
                report.yaml_in and Path(report.yaml_in).resolve() != resolved_input
            ):
                report.yaml_in = None
            report.yaml_out = (
                str(final_yaml)
                if document is not None and report.phase in document_phases
                else None
            )
        JSON_REPORT_WRITER.write(
            report_json_sidecar(staged_report),
            ValidationReport(phases=phases),
        )
        publish_map: dict[Path, Path | None] = {
            final_yaml: staged_yaml if document is not None else None,
            final_report: staged_report,
            report_json_sidecar(final_report): report_json_sidecar(staged_report),
        }
        _publish_abc_outputs(publish_map, workspace, final_report)
    except OSError as exc:
        raise ABCOutputError(exc, workspace) from exc
    cleanup_warning = None
    try:
        shutil.rmtree(workspace)
    except OSError as exc:
        cleanup_warning = str(exc)
    return ABCPipelineResult(
        phases=phases,
        report_path=final_report,
        yaml_path=final_yaml if document is not None else None,
        evidence_dir=workspace if workspace.exists() else None,
        cleanup_warning=cleanup_warning,
    )


_STANDARD_UPDATED_YAML_HEADER = """# ==============================================================================
# Updated YAML
# ==============================================================================
#
# This file has been updated by the SUEWS processor and is the updated version of the user provided YAML.
# Details of changes are in the generated report.
#
# ==============================================================================

"""


def render_yaml_with_standard_header(
    data: object, *, source_text: str | None = None
) -> str:
    """Serialise normalised YAML data under the standardised processor header."""
    rendered = yaml.dump(
        data,
        default_flow_style=False,
        sort_keys=False,
        allow_unicode=True,
    )
    if source_text and "#" in source_text:
        from .structure_checks import _retain_migration_comments  # ruff: ignore[import-outside-top-level]

        header = _STANDARD_UPDATED_YAML_HEADER
        clean_source = source_text.removeprefix(header).removeprefix(
            header.replace("\n", "\r\n")
        )
        rendered = _retain_migration_comments(clean_source, rendered)
    return _STANDARD_UPDATED_YAML_HEADER + rendered


def restamp_yaml_header(content: str) -> str:
    """Replace only the processor's own header, retaining authored comments."""
    header = _STANDARD_UPDATED_YAML_HEADER
    return header + content.removeprefix(header).removeprefix(header.replace("\n", "\r\n"))
