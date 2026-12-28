"""Output publication for SUEWS configuration validation.

The checks themselves run in memory (``validation.engine``). This module
writes the updated YAML, the text report and its JSON sidecar beside the
input as one set.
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
from dataclasses import dataclass, replace
from pathlib import Path

from .report_writer import REPORT_WRITER
from .report_schema import (
    JSON_REPORT_WRITER,
    SEVERITY_ERROR,
    SEVERITY_WARNING,
    Issue,
    PhaseReport,
    ValidationReport,
)
from ..problem_codes import INTERNAL_ERROR


def input_name_error(user_yaml_file: str | Path) -> str | None:
    """Return why *user_yaml_file* is not named as a YAML file, or ``None``."""
    if str(user_yaml_file).lower().endswith((".yml", ".yaml")):
        return None
    return f"Input file must be a YAML file (.yml or .yaml): {user_yaml_file}"


def report_json_sidecar(report_file: str | Path) -> Path:
    """Return the structured JSON sidecar path for a text report.

    Replace only the final suffix so any suffix in the target name survives.
    """
    return Path(report_file).with_suffix(".json")


@contextmanager
def _abc_publication_lock(report_path: Path) -> Iterator[None]:
    """Serialise publishers sharing a report or a fallback directory on this host.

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


class _OutputNamesTaken(Exception):
    """A fallback output already exists. Try the next number for the whole set."""


def _publish_abc_outputs(
    outputs: dict[Path, Path | None], workspace: Path, report_path: Path
) -> None:
    """Publish a fresh fallback set or replace the canonical YAML target's set.

    Staged source files stay in the invocation directory on failure while
    backups are restored over any partially published destinations. The lock
    covers backups through rollback, so a failed invocation cannot restore
    its backups over a later successful publisher's files.
    """
    # The second set for dataset is also the first for dataset-2. All
    # fallback publishers in this directory must agree on the lock key.
    fallback = report_path.name.startswith("report-")
    lock_key = report_path.with_name("report-") if fallback else report_path
    left = "unchanged"
    try:
        with _abc_publication_lock(lock_key):
            backups = {}
            for index, destination in enumerate(outputs):
                if fallback:
                    if os.path.lexists(destination):
                        raise _OutputNamesTaken
                    continue
                if destination.is_dir() and not destination.is_symlink():
                    raise IsADirectoryError(destination)
                if os.path.lexists(destination):
                    backup = workspace / f"previous_{index}"
                    shutil.copy2(destination, backup, follow_symlinks=False)
                    backups[destination] = backup
            left = None  # Until every replacement is done, or undone.
            _replace_outputs(outputs, backups, workspace)
            left = "replaced"
    except KeyboardInterrupt as exc:
        # What the interruption left on disk, for the caller's message.
        if not hasattr(exc, "outputs_left"):
            exc.outputs_left = left
        raise


def _replace_outputs(
    outputs: dict[Path, Path | None], backups: dict[Path, Path], workspace: Path
) -> None:
    """Replace each output, putting *backups* back if one replacement fails."""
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
            if isinstance(exc, KeyboardInterrupt):
                exc.outputs_left = "unchanged"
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


def _output_paths(user_path: Path, number: int) -> tuple[Path, Path]:
    """Return the updated YAML and text report paths beside the resolved input."""
    if input_name_error(user_path) is None:
        return (
            user_path.with_name(f"updated_{user_path.name}"),
            user_path.with_name(f"report_{user_path.stem}.txt"),
        )
    # Keep all three names distinct from the outputs of a sibling <target>.yml.
    name = user_path.name if number == 1 else f"{user_path.name}-{number}"
    return (
        user_path.with_name(f"updated-{name}.yml"),
        user_path.with_name(f"report-{name}.txt"),
    )


def _name_phase_outputs(
    phases: Sequence[PhaseReport],
    document_phases: Sequence[str],
    user_path: Path,
    report_path: Path,
    yaml_path: Path | None,
) -> None:
    """Use the selected set of paths, never the unpublished intermediate files."""
    resolved_input = user_path.resolve()
    json_path = report_json_sidecar(report_path)
    for index, report in enumerate(phases):
        # Only the first check reads the input. Later checks read a staged copy.
        if index > 0 or (
            report.yaml_in and Path(report.yaml_in).resolve() != resolved_input
        ):
            report.yaml_in = None
        report.text_report_path = str(report_path)
        report.json_report_path = str(json_path)
        report.yaml_out = (
            str(yaml_path)
            if yaml_path is not None and report.phase in document_phases
            else None
        )


def _stage_reports(
    path: Path, report: ValidationReport, *, mode: str, science_fixes: str
) -> None:
    """Neither report includes phase paths, so render each only once."""
    from .renderers import render_text_report

    REPORT_WRITER.write(
        path, render_text_report(report, mode=mode, science_fixes=science_fixes)
    )
    JSON_REPORT_WRITER.write(report_json_sidecar(path), report)


def _write_outputs(
    user_path: Path,
    validation_report: ValidationReport,
    document: str | None,
    document_phases: Sequence[str],
    *,
    mode: str,
    science_fixes: str,
) -> ABCPipelineResult:
    """Write the outputs of *validation_report* beside *user_path*, once.

    Publish a text report, its JSON sidecar and, when *document* is given,
    an updated YAML copy. The phases in *document_phases* record its path.
    For a YAML target, replace the previous set and remove a stale copy
    when there is no document. For other targets, take the first free set
    of three names, even when writing only reports. Roll back on failure.

    Raises
    ------
    ABCOutputError
        If writing or publishing a file fails; ``evidence_dir`` names the
        kept workspace.
    """
    number = 1
    final_yaml, final_report = _output_paths(user_path, number)
    phases = validation_report.phases
    workspace = Path(
        tempfile.mkdtemp(prefix=".suews-validate-", dir=user_path.parent)
    )
    # The phases name the published files; a failed publication puts back
    # what they named before, so that no report names a file never written.
    path_fields = ("text_report_path", "json_report_path", "yaml_in", "yaml_out")
    named_before = [
        {name: getattr(report, name) for name in path_fields} for report in phases
    ]
    replacing = False
    try:
        staged_yaml = workspace / final_yaml.name
        staged_report = workspace / final_report.name
        if document is not None:
            with open(staged_yaml, "w", encoding="utf-8", newline="\n") as f:
                f.write(document)
        _stage_reports(
            staged_report, validation_report, mode=mode, science_fixes=science_fixes
        )
        while True:
            _name_phase_outputs(
                phases,
                document_phases,
                user_path,
                final_report,
                final_yaml if document is not None else None,
            )
            publish_map: dict[Path, Path | None] = {
                final_yaml: staged_yaml if document is not None else None,
                final_report: staged_report,
                report_json_sidecar(final_report): report_json_sidecar(staged_report),
            }
            replacing = True
            try:
                _publish_abc_outputs(publish_map, workspace, final_report)
                break
            except _OutputNamesTaken:
                replacing = False
                number += 1
                final_yaml, final_report = _output_paths(user_path, number)
    except BaseException as exc:
        if getattr(exc, "outputs_left", None) == "replaced":
            # Interrupted while releasing the lock: the new files are in place.
            exc.published = (final_report, final_yaml if document is not None else None)
        else:
            for report, before in zip(phases, named_before):
                for name, value in before.items():
                    setattr(report, name, value)
        if isinstance(exc, OSError):
            raise ABCOutputError(exc, workspace) from exc
        if not replacing:
            # Nothing was replaced yet, so the workspace holds only staged
            # copies.
            if isinstance(exc, KeyboardInterrupt):
                exc.outputs_left = "unchanged"
            shutil.rmtree(workspace, ignore_errors=True)
        else:
            # It may hold the only backups of earlier outputs: keep it, and
            # say where it is.
            exc.add_note(f"Files kept in: {workspace}")
            try:
                exc.evidence_dir = workspace
            except AttributeError:  # An exception type that takes no attributes.
                pass
        raise
    cleanup_warning = None
    try:
        shutil.rmtree(workspace)
    except OSError as exc:
        cleanup_warning = str(exc)
    except KeyboardInterrupt as exc:
        # The new outputs are all in place: only the clean-up was stopped.
        exc.outputs_left = "replaced"
        exc.published = (final_report, final_yaml if document is not None else None)
        exc.evidence_dir = workspace if workspace.exists() else None
        raise
    return ABCPipelineResult(
        phases=phases,
        report_path=final_report,
        yaml_path=final_yaml if document is not None else None,
        evidence_dir=workspace if workspace.exists() else None,
        cleanup_warning=cleanup_warning,
    )


@dataclass(frozen=True)
class PublicationResult:
    """What :func:`publish` wrote, or why it wrote nothing.

    Attributes
    ----------
    report : ValidationReport or None
        The run's report once publishing is known, which every presenter
        reads: the report given to :func:`publish`, or, when publishing
        failed, a copy of it with *failure* as one more finding, so that its
        verdict is ``incomplete``.
    report_path, yaml_path : pathlib.Path or None
        The published text report and updated YAML.
    evidence_dir : pathlib.Path or None
        The private workspace, when it was kept after a failure.
    cleanup_issue : Issue or None
        A warning that the workspace could not be removed after publishing.
    failure : Issue or None
        The finding for a failed publication; it is also in *report*.
    exception : Exception or None
        The exception behind *failure*.
    """

    report: ValidationReport | None = None
    report_path: Path | None = None
    yaml_path: Path | None = None
    evidence_dir: Path | None = None
    cleanup_issue: Issue | None = None
    failure: Issue | None = None
    exception: BaseException | None = None

    @property
    def written(self) -> bool:
        """Whether the outputs were published."""
        return self.report_path is not None


def publication_issue(exc: BaseException, *, write: bool) -> Issue:
    """Return the finding for a publication stopped by *exc*.

    *write* says that writing the files failed, rather than rendering them.
    The message says that validation could not finish and gives the error,
    with any note the rollback attached to it.
    """
    notes = [str(note) for note in getattr(exc, "__notes__", ())]
    error = "; ".join([str(exc) or type(exc).__name__, *notes])
    if write:
        message = f"Validation could not finish: the outputs could not be written: {error}"
    else:
        message = (
            "Validation could not finish: publishing the outputs failed: "
            f"{type(exc).__name__}: {error}"
        )
    return Issue(
        phase="C",
        severity=SEVERITY_ERROR,
        code=INTERNAL_ERROR,
        message=message,
        category="PIPELINE",
        verdict="incomplete",
        rule_id="pipeline_exception",
        _envelope_error="FILE_WRITE_ERROR" if write else None,
    )


def _with_failure(report: ValidationReport, failure: Issue) -> ValidationReport:
    """Return a copy of *report* whose last check also reports *failure*.

    The finding's ``incomplete`` verdict makes the report's verdict
    ``incomplete``, as an error inside the validator does; no rule's
    evaluation record is changed, since every check ran. *report* itself
    is left as it is.
    """
    if not report.phases:
        return replace(report, phases=[PhaseReport(phase=failure.phase, issues=[failure])])
    last = report.phases[-1]
    return replace(
        report,
        phases=[*report.phases[:-1], replace(last, issues=[*last.issues, failure])],
    )


def _failed(
    report: ValidationReport,
    failure: Issue,
    exception: BaseException,
    evidence_dir: Path | None = None,
) -> PublicationResult:
    """Return the result of a publication stopped by *exception*."""
    return PublicationResult(
        report=_with_failure(report, failure),
        evidence_dir=evidence_dir,
        failure=failure,
        exception=exception,
    )


def _interrupted_message(exc: BaseException) -> str:
    """Describe an interrupted publication and what it left behind.

    *exc* is an :class:`ABCPublicationInterrupted`, which names the outputs
    rollback could not restore, or a bare ``KeyboardInterrupt``, whose
    ``outputs_left`` says that the earlier outputs are as they were
    (``"unchanged"``) or that the new ones are all in place
    (``"replaced"``). When it is absent or None (a second interruption
    stopped the rollback, for example) neither is claimed.
    """
    unrestored = getattr(exc, "unrestored", None)
    if not unrestored:
        reason = str(exc) or type(exc).__name__
        left = {
            "unchanged": "the earlier outputs were left as they were.",
            "replaced": "the new outputs were written, but temporary files may remain.",
        }.get(
            getattr(exc, "outputs_left", None),
            "the outputs may be a mix of earlier and new files; check them or run again.",
        )
        return f"Validation interrupted during output publication ({reason}); {left}"
    lines = [str(exc)]
    for item in unrestored:
        recovery = (
            f"previous copy kept at {item.backup}" if item.backup
            else "no previous copy existed; delete it"
        )
        lines.append(f"  {item.path}: {item.error} ({recovery})")
    return "\n".join(lines)


def interrupted_publication(
    report: ValidationReport, exc: BaseException
) -> PublicationResult:
    """Return the result of publishing *report* when *exc* interrupted it.

    :func:`publish` lets an interruption propagate; this is what a caller
    presents before letting it go on. The finding is the one a failed write
    gives (2003), with the recovery sentence for each output the rollback
    could not put back, or a sentence saying what the interruption left. The
    published paths are given when the new outputs are all in place.
    """
    failure = replace(
        publication_issue(exc, write=True), message=_interrupted_message(exc)
    )
    report_path, yaml_path = getattr(exc, "published", (None, None))
    return replace(
        _failed(report, failure, exc, getattr(exc, "evidence_dir", None)),
        report_path=report_path,
        yaml_path=yaml_path,
    )


def _cleanup_issue(result: ABCPipelineResult) -> Issue | None:
    """Return the warning for a workspace left behind, or ``None``."""
    if not result.cleanup_warning:
        return None
    evidence_note = (
        f" Files kept in: {result.evidence_dir}" if result.evidence_dir else ""
    )
    return Issue(
        phase="C",
        severity=SEVERITY_WARNING,
        code="validator.cleanup_warning",
        message=f"{result.cleanup_warning}{evidence_note}",
        category="PIPELINE",
        rule_id="cleanup_warning",
    )


#: Runs that publish nothing when they produced no document: the file was not
#: read as YAML, a policy stopped the run, or the validator failed. A
#: document the entry read and refused still gets its reports.
_PUBLISHES_NOTHING = frozenset({"unread", "policy", "selection", "internal"})


def publish(report: ValidationReport) -> PublicationResult:
    """Write the outputs of *report* beside its input, and say what happened.

    *report* must come from :func:`~supy.data_model.validation.engine.validate`
    with ``render_document=True``. A failure is returned, not raised, and
    leaves the earlier outputs as they were, unless restoring them also
    failed, which its message says; an interruption propagates. The
    result's ``report`` is the run's report with any failure added.

    A run that read no YAML (a missing or unreadable file, a refused name, a
    syntax error), that a policy stopped, that was asked to accept a
    suggestion the file does not have or that failed inside the validator
    publishes nothing, which is not a failure. A document the entry read
    and refused (an unsupported schema version, an alias that refers to
    itself) gets its two reports. Publishing reports alone removes the
    stale updated copy for a YAML target. For a link to a target without
    a YAML extension, publication uses fresh names and keeps earlier sets.

    Raises
    ------
    ValueError
        If the report was made without ``render_document=True``.
    """
    if not report._render_requested:
        raise ValueError(
            "publish() needs a report made with ValidationOptions(render_document=True)."
        )
    # A document that could not be rendered is a failure even when the run
    # also stopped early, so it is looked at first.
    if report._document_error is not None:
        return _failed(
            report,
            publication_issue(report._document_error, write=False),
            report._document_error,
        )
    document = report._document
    if document is None and report._stop in _PUBLISHES_NOTHING:
        return PublicationResult(report=report)
    try:
        result = _write_outputs(
            report._source_path,
            report,
            document.text if document is not None else None,
            document.phases if document is not None else (),
            mode=report._render_mode,
            science_fixes=report._render_science_fixes,
        )
    except Exception as exc:
        return _failed(
            report,
            publication_issue(exc, write=isinstance(exc, OSError)),
            exc,
            getattr(exc, "evidence_dir", None),
        )
    return PublicationResult(
        report=report,
        report_path=result.report_path,
        yaml_path=result.yaml_path,
        evidence_dir=result.evidence_dir,
        cleanup_issue=_cleanup_issue(result),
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
