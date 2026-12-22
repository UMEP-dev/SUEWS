"""SUEWS YAML Configuration Processor

Runs the unified SUEWS configuration validation workflow:
- Configuration structure check and parameter detection
- Physics validation and automatic adjustments
- Configuration consistency validation based on physics options
"""

from __future__ import annotations

import supy
import sys
import os
import argparse
import errno
import hashlib
import json
import yaml
from typing import Any, Optional, Tuple
import importlib.resources
import shutil
import tempfile
import io
from contextlib import contextmanager, redirect_stderr, redirect_stdout
from collections.abc import Callable, Iterator, Mapping, Sequence
from dataclasses import dataclass
from pathlib import Path

from .report_writer import REPORT_WRITER, sync_text_report_stopping_phase
from .report_schema import (
    JSON_REPORT_WRITER,
    SEVERITY_ERROR,
    SEVERITY_WARNING,
    Issue,
    PhaseReport,
    ValidationReport,
    is_invalid_field_finding,
    populate_blocked_rules,
)
from ..problem_codes import INTERNAL_ERROR
from ...core._yaml_io import load_user_yaml, safe_load_yaml
from ...core.model import REQUIRED_PHYSICS_OPTIONS, REQUIRED_STEBBS_SWITCHES
from ...core.profile import (
    normalise_hourly_profile_keys_in_raw_config,
    normalise_ten_minute_profile_keys_in_raw_config,
)

# Import Phase A and B functions
try:
    from .structure_checks import (
        _MISSING as _PHASE_A_MISSING,
        annotate_missing_parameters,
        combine_vertical_checks,
        detect_nlayer_from_yaml_data,
    )
    from .science_checks import run_science_check
except ImportError as e:
    print(f"Error importing required modules: {e}")
    print("Make sure phase modules are in the same directory")
    sys.exit(1)


# Critical physics parameters that the user must declare explicitly.
# Each entry is a key under ``model.physics`` whose absence in the user's
# input YAML is reported as a ``MISSING_REQUIRED_FIELD`` finding by the
# dry-run JSON path and as ``A.MISSING_PARAM.CRITICAL`` by Phase A.
# Pydantic auto-fills these with enum defaults, so a structural-presence
# check on the raw YAML is required to surface them — runtime expects
# the user to make explicit physics choices rather than inheriting
# silently from defaults (gh#1409).
# ``model.physics.stebbs.*``: `detect_pydantic_defaults` recurses into nested
# dicts and keys the critical-null check on the bare leaf name, while
# `enabled`/`parameters` are omitted so leaving STEBBS off is never flagged.
CRITICAL_PHYSICS_PARAMS = REQUIRED_PHYSICS_OPTIONS + REQUIRED_STEBBS_SWITCHES


def detect_nlayer_from_user_yaml(user_yaml_file: str) -> int:
    """Detect nlayer value from user YAML file.

    Args:
        user_yaml_file: Path to user YAML configuration file

    Returns:
        nlayer value (defaults to 3 if not found or on error)
    """
    try:
        with open(user_yaml_file, "r", encoding="utf-8") as f:
            user_data = load_user_yaml(f)
        return detect_nlayer_from_yaml_data(user_data)
    except Exception:
        # Silently default to 3 on any error
        return 3


def detect_pydantic_defaults(
    original_data: dict,
    processed_data: dict,
    path: str = "",
    standard_data: dict = None,
) -> tuple:
    """Detect where the validation system applied defaults and separate critical nulls from normal defaults."""
    # Critical physics parameters that get converted to int() in df_state.
    # Sourced from the module-level CRITICAL_PHYSICS_PARAMS so the dry-run
    # JSON path, Phase A, and Pydantic critical-null check share one list
    # (gh#1409). The detection here only needs the strict-required subset
    # used by the runtime int() conversion.
    _CRITICAL_PHYSICS_PARAMS_LOCAL = CRITICAL_PHYSICS_PARAMS

    # Internal parameters that are not used by SUEWS and should not be reported to users
    # These are typically legacy parameter names or unused model components
    INTERNAL_UNUSED_PARAMS = [
        "_yaml_path",
        "_auto_generate_annotated",
        "_yaml_raw",  # Raw-YAML snapshot stored as a Pydantic extra (gh#1333 follow-up).
                     # If walked, every field inside it gets falsely flagged
                     # "found missing" because the parallel original_data has no
                     # `_yaml_raw` key (gh#1353).
    ]

    def parameter_exists_in_standard(param_path: str, standard_data: dict) -> bool:
        """Check if parameter exists in standard config at given path."""
        if not standard_data:
            return True

        # Navigate to the parameter using the path
        path_parts = param_path.split(".") if param_path else []
        current = standard_data

        for part in path_parts:
            if "[" in part and "]" in part:
                array_name = part.split("[")[0]
                if array_name not in current or not isinstance(
                    current[array_name], list
                ):
                    return False
                current = current[array_name][0] if current[array_name] else {}
            else:
                if not isinstance(current, dict) or part not in current:
                    return False
                current = current[part]

        return True

    critical_nulls = []
    normal_defaults = []

    if original_data is None:
        original_data = {}
    if processed_data is None:
        processed_data = {}

    if isinstance(processed_data, dict) and isinstance(original_data, dict):
        for key, processed_value in processed_data.items():
            # Skip pydantic extras that mirror raw YAML / carry private metadata.
            # Without this guard, dict-valued internals (e.g. `_yaml_raw`) are
            # recursed into and every nested user-set field gets flagged
            # "found missing" because `original_data` has no parallel key (gh#1353).
            if key.startswith("_") or key in INTERNAL_UNUSED_PARAMS:
                continue
            current_path = f"{path}.{key}" if path else key
            original_value = original_data.get(key)

            if isinstance(processed_value, dict) and "value" in processed_value:
                original_ref_value = (
                    original_value.get("value")
                    if isinstance(original_value, dict)
                    else original_value
                )
                processed_ref_value = processed_value.get("value")

                if original_ref_value is None and processed_ref_value is not None:
                    if key in INTERNAL_UNUSED_PARAMS:
                        continue

                    was_missing = key not in original_data
                    status_text = "found missing" if was_missing else "found null"

                    normal_defaults.append({
                        "field_path": current_path,
                        "original_value": original_ref_value,
                        "default_value": processed_ref_value,
                        "field_name": key,
                        "status": status_text,
                    })
                elif (
                    original_ref_value is None
                    and processed_ref_value is None
                    and original_value is not None
                ):
                    if key in INTERNAL_UNUSED_PARAMS:
                        continue

                    if key in _CRITICAL_PHYSICS_PARAMS_LOCAL:
                        critical_nulls.append({
                            "field_path": current_path,
                            "original_value": original_ref_value,
                            "field_name": key,
                            "parameter_type": "physics",
                        })
            elif (
                not isinstance(processed_value, (dict, list))
                and processed_value is not None
            ):
                if key in INTERNAL_UNUSED_PARAMS:
                    continue

                if key not in original_data and parameter_exists_in_standard(
                    current_path, standard_data
                ):
                    normal_defaults.append({
                        "field_path": current_path,
                        "original_value": None,
                        "default_value": processed_value,
                        "field_name": key,
                        "status": "found missing",
                    })
            elif isinstance(processed_value, dict):
                nested_critical, nested_defaults = detect_pydantic_defaults(
                    original_value, processed_value, current_path, standard_data
                )
                critical_nulls.extend(nested_critical)
                normal_defaults.extend(nested_defaults)
            elif isinstance(processed_value, list) and isinstance(original_value, list):
                for i, (orig_item, proc_item) in enumerate(
                    zip(original_value, processed_value)
                ):
                    # Use GRIDID for sites array instead of numeric index
                    if (
                        current_path == "sites"
                        and isinstance(orig_item, dict)
                        and "gridiv" in orig_item
                    ):
                        gridiv = orig_item["gridiv"]
                        # Handle RefValue objects
                        if isinstance(gridiv, dict) and "value" in gridiv:
                            gridid = gridiv["value"]
                        else:
                            gridid = gridiv
                        list_path = f"{current_path}.{gridid}"
                    else:
                        list_path = f"{current_path}[{i}]"
                    nested_critical, nested_defaults = detect_pydantic_defaults(
                        orig_item, proc_item, list_path, standard_data
                    )
                    critical_nulls.extend(nested_critical)
                    normal_defaults.extend(nested_defaults)
            else:
                if (
                    key not in original_data
                    and processed_value is not None
                    and not key.startswith("_")
                    and key not in INTERNAL_UNUSED_PARAMS
                    and parameter_exists_in_standard(current_path, standard_data)
                ):
                    normal_defaults.append({
                        "field_path": current_path,
                        "original_value": None,
                        "default_value": str(processed_value),
                        "field_name": key,
                        "status": "found missing",
                    })

    return critical_nulls, normal_defaults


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


REPORT_SUMMARY_SECTIONS = (
    "ACTION NEEDED",
    "REVIEW ADVISED",
    "SUGGESTED UPDATES",
    "APPLIED UPDATES",
    "INFO",
    "NO ACTION NEEDED",
)


def extract_no_action_messages_from_report(report_file: str) -> list:
    """Extract non-blocking summary messages from a validation report."""
    messages = []

    if not report_file or not os.path.exists(report_file):
        return messages

    try:
        content = REPORT_WRITER.read(report_file)

        lines = content.split("\n")
        current_section = None

        for line in lines:
            stripped = line.strip()
            if stripped.startswith("## "):
                section = stripped[3:].strip()
                if section in REPORT_SUMMARY_SECTIONS:
                    current_section = "INFO" if section == "NO ACTION NEEDED" else section
                    messages.append(f"## {current_section}")
                else:
                    current_section = None
                continue
            elif stripped.startswith("#") and current_section:
                # Skip any separator lines (like # ==================================================)
                continue
            elif current_section and stripped:
                messages.append(line)

    except Exception:
        pass  # Skip if can't read file

    return messages


def create_consolidated_report(
    phases_run: list,
    no_action_messages: list,
    final_report_file: str,
    mode: str = "public",
) -> None:
    """Create final consolidated report preserving non-blocking sections."""
    import sys

    debug = os.environ.get("SUEWS_DEBUG", "").lower() in ("1", "true", "yes")
    if debug:
        print(f"[DEBUG] create_consolidated_report called", file=sys.stderr)
        print(f"[DEBUG]   final_report_file: {final_report_file}", file=sys.stderr)
        print(f"[DEBUG]   phases_run: {phases_run}", file=sys.stderr)
        print(f"[DEBUG]   no_action_messages count: {len(no_action_messages)}", file=sys.stderr)

    # Use unified report title for all validation phases
    title = "SUEWS Validation Report"

    section_messages = {
        "ACTION NEEDED": [],
        "REVIEW ADVISED": [],
        "SUGGESTED UPDATES": [],
        "APPLIED UPDATES": [],
        "INFO": [],
    }
    current_section = "INFO"

    for message in no_action_messages:
        stripped = str(message).strip()
        if stripped == "- All validations passed with no issues detected":
            continue
        if stripped.startswith("## "):
            section = stripped[3:].strip()
            current_section = "INFO" if section == "NO ACTION NEEDED" else section
            if current_section not in section_messages:
                current_section = "INFO"
            continue
        section_messages[current_section].append(message)

    filtered_sections = {}
    for section, messages in section_messages.items():
        seen = set()
        deduplicated_messages = []
        for message in messages:
            if message not in seen:
                seen.add(message)
                deduplicated_messages.append(message)

        filtered_messages = []
        i = 0
        while i < len(deduplicated_messages):
            msg = deduplicated_messages[i]
            if (
                msg.strip().startswith("- ")
                and not msg.strip().startswith("-- ")
                and msg.strip().endswith(":")
            ):
                if i + 1 < len(deduplicated_messages) and deduplicated_messages[
                    i + 1
                ].strip().startswith("-- "):
                    filtered_messages.append(msg)
            else:
                filtered_messages.append(msg)
            i += 1
        filtered_sections[section] = filtered_messages

    # Build final report content
    report_content = f"""# {title}
# {"=" * 50}
# Mode: {"Public" if mode.lower() == "public" else mode.title()}
# {"=" * 50}"""

    has_messages = False
    for section in (
        "ACTION NEEDED",
        "REVIEW ADVISED",
        "SUGGESTED UPDATES",
        "APPLIED UPDATES",
        "INFO",
    ):
        messages = filtered_sections.get(section, [])
        if not messages:
            continue
        has_messages = True
        report_content += f"\n\n## {section}"
        for message in messages:
            report_content += f"\n{message}"

    if not has_messages:
        report_content += "\n\n## INFO"
        report_content += "\n- All validations passed with no issues detected"

    report_content += f"\n\n# {'=' * 50}"

    # Write final consolidated report
    if debug:
        print(f"[DEBUG]   report_content length: {len(report_content)} chars", file=sys.stderr)
        print(f"[DEBUG]   Writing to: {final_report_file}", file=sys.stderr)

    REPORT_WRITER.write(final_report_file, report_content)

    if debug:
        actual_size = os.path.getsize(final_report_file) if os.path.exists(final_report_file) else -1
        print(f"[DEBUG]   File written, actual size on disk: {actual_size} bytes", file=sys.stderr)


def report_json_sidecar(report_file: str | Path) -> Path:
    """Return the structured JSON sidecar path for a text report.

    Assumes the caller's report path uses a single trailing suffix (the
    convention in this pipeline is `report_<config>.txt`); any path is
    coerced via ``Path.with_suffix(".json")``.
    """
    return Path(report_file).with_suffix(".json")


def _sync_report_json_paths(
    json_file: Path, text_report: Path, yaml_out: str | Path | None = None
) -> None:
    """Keep moved/copied sidecar metadata aligned with its final report name.

    Failures to parse or rewrite the sidecar are swallowed by design: this
    only updates non-critical bookkeeping fields, so a malformed or
    unreadable sidecar must not break the surrounding move/copy.
    """
    try:
        payload = json.loads(json_file.read_text(encoding="utf-8"))
    except Exception:
        return

    if not isinstance(payload, dict):
        return

    payload["text_report_path"] = str(text_report)
    payload["json_report_path"] = str(json_file)
    if yaml_out is not None:
        payload["yaml_out"] = str(yaml_out)
    json_file.write_text(
        json.dumps(payload, indent=2, ensure_ascii=False) + "\n",
        encoding="utf-8",
        newline="\n",
    )


def move_report_with_json(
    source_report: str | Path,
    final_report: str | Path,
    final_yaml: str | Path | None = None,
) -> None:
    """Move a text report and its JSON sidecar to final user-facing names."""
    if not source_report or not final_report:
        return

    source = Path(source_report)
    final = Path(final_report)

    if source.exists() and source != final:
        shutil.move(source, final)

    source_json = report_json_sidecar(source)
    final_json = report_json_sidecar(final)
    if source_json.exists():
        if source_json != final_json:
            shutil.move(source_json, final_json)
        _sync_report_json_paths(final_json, final, final_yaml)


def copy_report_with_json(
    source_report: str | Path,
    final_report: str | Path,
    final_yaml: str | Path | None = None,
) -> None:
    """Copy a text report and its JSON sidecar to final user-facing names."""
    if not source_report or not final_report:
        return

    source = Path(source_report)
    final = Path(final_report)

    if source.exists() and source != final:
        shutil.copy2(source, final)

    source_json = report_json_sidecar(source)
    final_json = report_json_sidecar(final)
    if source_json.exists():
        if source_json != final_json:
            shutil.copy2(source_json, final_json)
        _sync_report_json_paths(final_json, final, final_yaml)


def unlink_report_with_json(report_file: str | Path) -> None:
    """Remove a text report and any structured JSON sidecar beside it."""
    if not report_file:
        return

    report_path = Path(report_file)
    for path in (report_path, report_json_sidecar(report_path)):
        if path.exists():
            path.unlink()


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


def _same_yaml_path(left: Path, right: Path) -> bool:
    """Return True when *left* and *right* name or resolve to the same file."""
    if os.path.normcase(os.path.abspath(left)) == os.path.normcase(
        os.path.abspath(right)
    ):
        return True
    try:
        if left.samefile(right):
            return True
    except OSError:
        pass
    try:
        return left.resolve(strict=False) == right.resolve(strict=False)
    except (OSError, RuntimeError):
        return False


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


PipelineResult = ABCPipelineResult


def run_pipeline(
    user_yaml_file: str,
    *,
    mode: str = "public",
    forcing: str = "on",
    science_fixes: str = "suggest",
    progress: Callable[[str], None] | None = None,
    _preloaded_user_data=_PHASE_A_MISSING,
    final_yaml_name: str | None = None,
    continue_on_error: bool = False,
    publish_rejected_yaml: bool = True,
    prepend_issues: Sequence[Issue] | None = None,
    prepend_rule_evaluations: Sequence[dict] | None = None,
    prepend_invalid_fields: Mapping[str, Any] | None = None,
    written_switch_paths: Mapping[str, str] | None = None,
    checkpoint: object | None = None,
    _prepared_conversion: _StagedConversion | None = None,
) -> ABCPipelineResult:
    """Run the unified validation pipeline in private staging, then publish atomically.

    Structure checks receive the original path so config-relative forcing
    resolves against the source directory; subsequent stages consume only this
    invocation's staged YAML. Rejections and I/O failures retain staging
    evidence.
    """
    workspace = Path(
        tempfile.mkdtemp(
            prefix=".suews-validate-",
            dir=Path(user_yaml_file).parent,
        )
    )
    try:
        cb = progress or (lambda _message: None)
        if (
            final_yaml_name is None
            and not continue_on_error
            and publish_rejected_yaml
            and not prepend_issues
            and not prepend_invalid_fields
            and written_switch_paths is None
            and _prepared_conversion is None
        ):
            return _run_abc_staged(
                user_yaml_file,
                None,
                workspace,
                mode,
                forcing,
                science_fixes,
                cb,
                _preloaded_user_data=_preloaded_user_data,
                prepend_rule_evaluations=prepend_rule_evaluations,
                checkpoint=checkpoint,
            )
        return _run_pipeline_staged(
            user_yaml_file,
            None,
            workspace,
            pipeline="ABC",
            mode=mode,
            forcing=forcing,
            science_fixes=science_fixes,
            progress=cb,
            _preloaded_user_data=_preloaded_user_data,
            final_yaml_name=final_yaml_name,
            continue_on_error=continue_on_error,
            publish_rejected_yaml=publish_rejected_yaml,
            prepend_issues=prepend_issues,
            prepend_rule_evaluations=prepend_rule_evaluations,
            prepend_invalid_fields=prepend_invalid_fields,
            written_switch_paths=written_switch_paths,
            checkpoint=checkpoint,
            _prepared_conversion=_prepared_conversion,
        )
    except OSError as exc:
        raise ABCOutputError(exc, workspace) from exc


def run_abc_pipeline(
    user_yaml_file: str,
    *,
    mode: str = "public",
    forcing: str = "on",
    science_fixes: str = "suggest",
    progress: Callable[[str], None] | None = None,
    prepend_issues: Sequence[Issue] | None = None,
    prepend_rule_evaluations: Sequence[dict] | None = None,
    _preloaded_user_data=_PHASE_A_MISSING,
    checkpoint: object | None = None,
) -> ABCPipelineResult:
    """Run the unified validation workflow in private staging, then publish outputs.

    The caller checks input/mode policy. Structure checks receive the original
    path, preserving config-relative forcing; subsequent stages consume only
    this invocation's generated YAML. Rejections and I/O failures retain evidence.
    """
    return run_pipeline(
        user_yaml_file,
        mode=mode,
        forcing=forcing,
        science_fixes=science_fixes,
        progress=progress,
        prepend_issues=prepend_issues,
        prepend_rule_evaluations=prepend_rule_evaluations,
        _preloaded_user_data=_preloaded_user_data,
        checkpoint=checkpoint,
    )


def _run_abc_staged(
    user_yaml_file: str,
    standard_yaml_file: str | None,
    workspace: Path,
    mode: str,
    forcing: str,
    science_fixes: str,
    progress: Callable[[str], None],
    *,
    _preloaded_user_data=_PHASE_A_MISSING,
    prepend_rule_evaluations: Sequence[dict] | None = None,
    checkpoint: object | None = None,
) -> ABCPipelineResult:
    """Execute the ABC workflow within one private staging directory."""
    return _run_pipeline_staged(
        user_yaml_file,
        standard_yaml_file,
        workspace,
        pipeline="ABC",
        mode=mode,
        forcing=forcing,
        science_fixes=science_fixes,
        progress=progress,
        _preloaded_user_data=_preloaded_user_data,
        prepend_rule_evaluations=prepend_rule_evaluations,
        checkpoint=checkpoint,
    )


@dataclass(frozen=True)
class _StagedConversion:
    """The staged pipeline's entry conversion (gh#2671)."""

    document: object = None
    text: str = ""
    source_label: str | None = None
    notices: tuple = ()
    error: PhaseReport | None = None
    entry_issues: tuple[Issue, ...] = ()
    checked_document: object = None
    written_switch_paths: Mapping[str, str] | None = None
    written_paths: Mapping[str, str] | None = None
    source_text: str | None = None

    @classmethod
    def from_entry(cls, entry, source_text: str | None, first_phase: str):
        """Use the captured text unless migration changed the document."""
        from .structure_checks import _dump_yaml_text  # ruff: ignore[import-outside-top-level]

        document = entry.publication_input
        # A malformed sites block can prevent migration while the converter
        # still normalises a numeric version. Keep authored text for publication.
        normalised = (
            isinstance(entry.document, dict)
            and isinstance(document, dict)
            and entry.document.get("schema_version") != document.get("schema_version")
        )
        return cls(
            document=document,
            error=entry.refusal,
            text=(
                _dump_yaml_text(entry.document, source_text=source_text)
                if normalised or entry.source_label or source_text is None
                else source_text
            ),
            source_label=entry.source_label,
            notices=entry.notice,
            entry_issues=tuple(entry.entry_issues(first_phase)),
            checked_document=entry.document,
            written_switch_paths=entry.written_switch_paths,
            written_paths=entry.written_paths,
            source_text=source_text,
        )


def _convert_staged_input(
    user_yaml_file: str,
    preloaded_user_data,
    *,
    first_phase: str,
    source_text: str | None = None,
) -> _StagedConversion:
    """Convert the staged input to the current schema, as the engine does.

    Uses the engine's own entry conversion, so the staged ``-p`` routes and
    the in-memory route report the same notice or error. Parse failures
    terminate the run before a later phase can reopen the input.
    """
    from ..engine import _load_source_in_memory, _prepare_validation_entry  # noqa: PLC0415

    if preloaded_user_data is _PHASE_A_MISSING:
        captured = []
        raw, _, error = _load_source_in_memory(
            user_yaml_file, first_phase=first_phase, text_out=captured, source_text=source_text
        )
        source_text = captured[0] if captured else None
        if error is not None:
            return _StagedConversion(error=error, source_text=source_text)
    else:
        raw = preloaded_user_data
    entry = _prepare_validation_entry(
        raw, user_yaml_file, Path(user_yaml_file), first_phase=first_phase
    )
    return _StagedConversion.from_entry(entry, source_text, first_phase)


def _run_pipeline_staged(
    user_yaml_file: str,
    standard_yaml_file: str | None,
    workspace: Path,
    *,
    pipeline: str,
    mode: str,
    forcing: str,
    science_fixes: str,
    progress: Callable[[str], None],
    _preloaded_user_data=_PHASE_A_MISSING,
    final_yaml_name: str | None = None,
    continue_on_error: bool = False,
    publish_rejected_yaml: bool = True,
    prepend_issues: Sequence[Issue] | None = None,
    prepend_rule_evaluations: Sequence[dict] | None = None,
    prepend_invalid_fields: Mapping[str, Any] | None = None,
    written_switch_paths: Mapping[str, str] | None = None,
    checkpoint: object | None = None,
    _prepared_conversion: _StagedConversion | None = None,
) -> ABCPipelineResult:
    """Execute any phase combination within one invocation staging directory."""
    from .report_schema import (
        merge_phase_findings,
        merge_typo_findings,
        rewrite_written_paths,
    )
    from ..readiness import (
        evaluate_runtime_readiness_for_config,
        missing_run_ready_records,
    )
    from .renderers import render_text_report
    from .report_schema import JSON_REPORT_WRITER, SEVERITY_ERROR, ValidationReport
    from .report_writer import format_report_stopping_phase
    from .structure_checks import _dump_yaml_text  # noqa: PLC0415

    user_path = Path(user_yaml_file)
    basename = user_path.name
    stem = user_path.stem
    final_yaml = user_path.parent / (final_yaml_name or f"updated_{basename}")
    final_report = user_path.parent / f"report_{stem}.txt"

    uptodate_file = str(workspace / f"updatedA_{basename}")
    science_yaml_file = str(workspace / f"updatedB_{basename}")
    report_a_file = str(workspace / f"temp_reportA_{stem}.txt")
    report_b_file = str(workspace / f"temp_reportB_{stem}.txt")
    report_c_file = str(workspace / f"temp_reportC_{stem}.txt")
    staged_yaml = str(workspace / final_yaml.name)
    staged_report = str(workspace / final_report.name)

    phases_requested = list(pipeline)
    reports: list[PhaseReport] = []
    extra_issues = list(prepend_issues or ())
    source_yaml: str | None = None
    current_input = user_yaml_file
    phase_a_ran = False

    # One conversion at the entry, as the loader and the in-memory route do:
    # an older label is brought to the current schema before any phase reads
    # the document, and nothing later renames a field (gh#2671).
    converted_text = _PHASE_A_MISSING
    conversion = (
        _prepared_conversion
        if _prepared_conversion is not None
        else _convert_staged_input(
            user_yaml_file, _preloaded_user_data, first_phase=phases_requested[0]
        )
    )
    non_mapping_root = (
        pipeline == "ABC"
        and conversion.error is None
        and not isinstance(conversion.checked_document, Mapping)
    )
    if non_mapping_root:
        conversion = _StagedConversion(
            error=PhaseReport(
                phase=phases_requested[0],
                issues=[
                    Issue(
                        phase=phases_requested[0],
                        severity=SEVERITY_ERROR,
                        code="document.not_mapping",
                        message=(
                            "YAML root must be a mapping (got "
                            f"{type(conversion.checked_document).__name__})"
                        ),
                        category="STRUCTURE",
                        rule_id="yaml_not_mapping",
                    )
                ],
                yaml_in=user_yaml_file,
            ),
            checked_document=conversion.checked_document,
            source_text=conversion.source_text,
        )
    conversion_failed = conversion.error is not None
    has_clash_errors = bool(conversion.entry_issues)
    if has_clash_errors:
        clash_pub_path = workspace / f"clash_published_{basename}"
        # A normalised label can change the checked text without a migration.
        # Publish both authored spellings whenever the source layout still applies.
        clash_text = (
            conversion.source_text
            if conversion.source_label is None and conversion.source_text is not None
            else conversion.text
        )
        clash_pub_path.write_text(clash_text, encoding="utf-8")
    if conversion_failed:
        extra_issues = [*conversion.error.issues, *extra_issues]
    else:
        extra_issues = [
            *conversion.notices,
            *conversion.entry_issues,
            *extra_issues,
        ]
        # Every downstream file reader must see the snapshot scanned at entry,
        # even on a current schema or after an earlier check failed.
        _preloaded_user_data = conversion.checked_document
        converted_text = (
            _dump_yaml_text(conversion.checked_document)
            if has_clash_errors else conversion.text
        )
        converted_path = workspace / f"converted_{basename}"
        converted_path.write_text(converted_text, encoding="utf-8")
        current_input = str(converted_path)
    upstream_policy_error = any(i.severity == SEVERITY_ERROR for i in extra_issues)

    effective_written_paths = (
        conversion.written_switch_paths if written_switch_paths is None else written_switch_paths
    )

    phase_a_invalid_fields: dict[str, Any] = {}
    if "A" in phases_requested and not conversion_failed:
        progress("Configuration structure check...")
        phase_a_report = _run_phase_a(
            user_yaml_file,
            standard_yaml_file,
            uptodate_file,
            report_a_file,
            mode=mode,
            phase=pipeline,
            silent=True,
            forcing=forcing,
            _preloaded_user_data=_preloaded_user_data,
            _preloaded_user_text=converted_text,
            _publication_data=(
                conversion.document if has_clash_errors else _PHASE_A_MISSING
            ),
            _publication_text=(
                clash_text if has_clash_errors else _PHASE_A_MISSING
            ),
            _invalid_fields_out=phase_a_invalid_fields,
            _written_switch_paths=effective_written_paths,
        )
        reports.append(phase_a_report)
        source_yaml = uptodate_file
        phase_a_ran = True
        if (
            not phase_a_report.has_errors
            and not has_clash_errors
            and Path(uptodate_file).is_file()
        ):
            current_input = uptodate_file

    # A label the converter cannot read stops every phase: no check reads
    # content whose schema is unknown, whatever continue_on_error says.
    # Spelling clashes participate in stop-on-error. Collecting can still
    # run the remaining checks on the ranked input.
    can_continue = not conversion_failed and (
        (
            not upstream_policy_error
            and not has_clash_errors
            and (
                not reports
                or not any(r.has_errors for r in reports)
            )
        )
        or continue_on_error
    )
    if "B" in phases_requested and can_continue:
        progress("Scientific checks...")
        upstream_failed = any(r.has_errors for r in reports)
        upstream_suppressed = (
            upstream_policy_error or has_clash_errors or upstream_failed
        ) and science_fixes == "apply"
        effective_science_fixes = "off" if upstream_suppressed else science_fixes
        phase_b_report = _run_phase_b(
            user_yaml_file,
            current_input,
            standard_yaml_file,
            science_yaml_file,
            report_b_file,
            report_a_file if phase_a_ran else None,
            phase_a_performed=phase_a_ran,
            mode=mode,
            phase=pipeline,
            silent=True,
            science_fixes=effective_science_fixes,
            _written_switch_paths=effective_written_paths,
            _planner_skip_reason="upstream_failed" if upstream_suppressed else None,
        )
        if phase_a_ran:
            combine_vertical_checks(phase_a_report, phase_b_report)
        reports.append(phase_b_report)
        if phase_b_report.has_errors or has_clash_errors:
            if not phase_a_ran:
                source_yaml = science_yaml_file
        elif not upstream_failed:
            source_yaml = science_yaml_file
            current_input = science_yaml_file
            progress("[OK] Scientific checks completed")

    can_continue = not conversion_failed and (
        (
            not upstream_policy_error
            and not has_clash_errors
            and (
                not reports
                or not any(r.has_errors for r in reports)
            )
        )
        or continue_on_error
    )
    if "C" in phases_requested and can_continue:
        progress("Configuration consistency check...")
        upstream_failed = any(r.has_errors for r in reports)
        c_staged_yaml = str(workspace / f"updatedC_{basename}")
        phase_c_report = _run_phase_c(
            current_input,
            c_staged_yaml,
            report_c_file,
            mode=mode,
            phases_run=["C"],
            silent=True,
            check_missing_critical_physics="A" not in phases_requested,
            _source_label=conversion.source_label,
            _entry_prepared=True,
            _written_switch_paths=effective_written_paths,
        )
        reports.append(phase_c_report)
        merge_phase_findings(reports)

        if phase_c_report.has_errors:
            if len(reports) > 1 or not publish_rejected_yaml:
                phase_c_report.yaml_out = None
            else:
                if conversion.source_label is None and conversion.source_text is not None:
                    Path(c_staged_yaml).write_text(
                        restamp_yaml_header(conversion.source_text), encoding="utf-8"
                    )
                source_yaml = c_staged_yaml
        elif not upstream_policy_error and not has_clash_errors and not upstream_failed:
            source_yaml = c_staged_yaml

    if has_clash_errors and not (phase_a_ran and Path(uptodate_file).is_file()):
        source_yaml = str(clash_pub_path)

    if extra_issues:
        if reports:
            reports[0].issues = [*extra_issues, *reports[0].issues]
        else:
            reports.append(
                PhaseReport(
                    phase=phases_requested[0],
                    issues=extra_issues,
                    yaml_in=user_yaml_file,
                )
            )
    if prepend_rule_evaluations and reports:
        existing_evals = reports[0].extra.get("rule_evaluations", [])
        reports[0].extra["rule_evaluations"] = [
            *list(prepend_rule_evaluations),
            *(list(existing_evals) if isinstance(existing_evals, list) else []),
        ]

    combined_invalid = {
        **(prepend_invalid_fields or {}),
        **phase_a_invalid_fields,
    }
    if combined_invalid:
        from ..engine import _append_unreported_invalid_switches  # ruff: ignore[import-outside-top-level]

        _append_unreported_invalid_switches(
            reports,
            combined_invalid,
            first_phase=phases_requested[0],
            yaml_in=user_yaml_file,
        )

    if (
        pipeline == "ABC"
        and reports
        and (not conversion_failed or (non_mapping_root and checkpoint is not None))
        and (not any(report.has_errors for report in reports) or checkpoint is not None)
    ):
        # Evaluate the actual staged configuration (including Phase A/B
        # repairs) for configuration-only engine invariants and (when
        # forcing == "on" or checkpoint is provided) runtime readiness, while
        # keeping source_path=user_path so relative forcing paths still resolve
        # against the user's original directory.
        raw_for_readiness = (
            conversion.checked_document
            if (has_clash_errors or non_mapping_root)
            else None
        )
        staged_cfg_candidate = (
            None
            if non_mapping_root
            else (
                source_yaml
                if source_yaml and Path(source_yaml).is_file()
                else (current_input if Path(current_input).is_file() else None)
            )
        )
        if raw_for_readiness is None and staged_cfg_candidate is not None:
            try:
                raw_for_readiness = safe_load_yaml(
                    Path(staged_cfg_candidate).read_text(encoding="utf-8")
                )
            except Exception:
                raw_for_readiness = None
        if raw_for_readiness is None:
            raw_for_readiness = conversion.checked_document
        rt_issues, rt_records = evaluate_runtime_readiness_for_config(
            raw_for_readiness,
            source_path=user_path,
            forcing=forcing,
            phases=reports,
            checkpoint=checkpoint,
            _entry_prepared=True,
        )
        if rt_issues:
            reports[-1].issues.extend(rt_issues)
        if rt_records:
            existing_tail = reports[-1].extra.get("rule_evaluations", [])
            reports[-1].extra["rule_evaluations"] = [
                *(list(existing_tail) if isinstance(existing_tail, list) else []),
                *(rec.to_dict() for rec in rt_records),
            ]
    if pipeline == "ABC" and reports:
        missing_rt = missing_run_ready_records(
            reports,
            forcing=forcing,
            checkpoint_requested=checkpoint is not None,
        )
        if missing_rt:
            existing_tail = reports[-1].extra.get("rule_evaluations", [])
            reports[-1].extra["rule_evaluations"] = [
                *(list(existing_tail) if isinstance(existing_tail, list) else []),
                *missing_rt,
            ]

    rewrite_written_paths(
        reports,
        conversion.written_paths or effective_written_paths or {},
    )
    merge_phase_findings(reports)
    merge_typo_findings(
        reports,
        raw_data=(
            conversion.document
            if isinstance(conversion.document, Mapping)
            else None
        ),
    )
    populate_blocked_rules(reports)
    failed = any(report.has_errors for report in reports)

    yaml_available = bool(source_yaml) and Path(source_yaml).is_file()
    publish_yaml = yaml_available and (not failed or publish_rejected_yaml)
    if not yaml_available and not failed:
        raise FileNotFoundError(source_yaml or staged_yaml)
    if yaml_available and source_yaml != staged_yaml:
        shutil.copy2(source_yaml, staged_yaml)
    if yaml_available and not Path(staged_yaml).is_file():
        raise FileNotFoundError(staged_yaml)

    # Render consolidated text report directly from structured ValidationReport
    # (zero .txt regex scraping). Standalone Phase A without prepended policy
    # issues preserves Phase A's own text layout directly from report_a_file.
    if (
        pipeline == "A"
        and len(reports) == 1
        and not extra_issues
        and not combined_invalid
        and not any(
            rec.get("status") == "blocked" for rec in reports[0].rule_evaluations
        )
        and Path(report_a_file).is_file()
    ):
        rendered_text = format_report_stopping_phase(
            REPORT_WRITER.read(report_a_file), reports
        )
    else:
        rendered_text = render_text_report(
            ValidationReport(phases=reports),
            mode=mode,
            science_fixes=science_fixes,
        )
    REPORT_WRITER.write(staged_report, rendered_text)

    converted_input = str(workspace / f"converted_{basename}")
    for report in reports:
        report.text_report_path = str(final_report)
        report.json_report_path = str(report_json_sidecar(final_report))
        if report.yaml_in == converted_input:
            # The phase read the entry's converted copy of the user's file;
            # the report names the file the user gave.
            report.yaml_in = user_yaml_file
        if not failed and report.yaml_in != user_yaml_file:
            report.yaml_in = None
        if report.yaml_out:
            if not Path(report.yaml_out).is_file() or (failed and not publish_yaml):
                report.yaml_out = None
            elif not failed:
                report.yaml_out = str(final_yaml)
    JSON_REPORT_WRITER.write(
        report_json_sidecar(staged_report),
        ValidationReport(phases=reports),
    )

    publish_map: dict[Path, Path | None] = {}
    if publish_yaml:
        publish_map[final_yaml] = Path(staged_yaml)
    elif (not failed or publish_rejected_yaml) and not _same_yaml_path(
        final_yaml, user_path
    ):
        publish_map[final_yaml] = None
    publish_map[final_report] = Path(staged_report)
    publish_map[report_json_sidecar(final_report)] = report_json_sidecar(staged_report)

    _publish_abc_outputs(
        publish_map,
        workspace,
        final_report,
    )
    cleanup_warning = None
    if not failed:
        try:
            shutil.rmtree(workspace)
        except OSError as exc:
            cleanup_warning = str(exc)
    return ABCPipelineResult(
        phases=reports,
        report_path=final_report,
        yaml_path=final_yaml if publish_yaml else None,
        evidence_dir=workspace if workspace.exists() else None,
        cleanup_warning=cleanup_warning,
    )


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
    return _write_outputs(
        Path(user_yaml_file),
        ValidationReport(phases=list(phases)),
        document,
        document_phases,
        mode=mode,
        science_fixes=science_fixes,
    )


def _write_outputs(
    user_path: Path,
    validation_report: ValidationReport,
    document: str | None,
    document_phases: Sequence[str],
    *,
    mode: str,
    science_fixes: str,
) -> ABCPipelineResult:
    """Stage and replace the output files; see :func:`publish_validation_outputs`."""
    from .renderers import render_text_report

    final_yaml = user_path.parent / f"updated_{user_path.name}"
    final_report = user_path.parent / f"report_{user_path.stem}.txt"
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
        REPORT_WRITER.write(
            staged_report,
            render_text_report(
                validation_report, mode=mode, science_fixes=science_fixes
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
        JSON_REPORT_WRITER.write(report_json_sidecar(staged_report), validation_report)
        publish_map: dict[Path, Path | None] = {
            final_yaml: staged_yaml if document is not None else None,
            final_report: staged_report,
            report_json_sidecar(final_report): report_json_sidecar(staged_report),
        }
        replacing = True
        _publish_abc_outputs(publish_map, workspace, final_report)
    except BaseException as exc:
        for report, before in zip(phases, named_before):
            for name, value in before.items():
                setattr(report, name, value)
        if isinstance(exc, OSError):
            raise ABCOutputError(exc, workspace) from exc
        if not replacing:
            # Nothing was replaced yet, so the workspace holds only staged
            # copies.
            shutil.rmtree(workspace, ignore_errors=True)
        else:
            # It may hold the only backups of earlier outputs: keep it, and
            # say where it is.
            exc.add_note(f"Evidence preserved at: {workspace}")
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
    report_path, yaml_path : pathlib.Path or None
        The published text report and updated YAML.
    evidence_dir : pathlib.Path or None
        The private workspace, when it was kept after a failure.
    cleanup_issue : Issue or None
        A warning that the workspace could not be removed after publishing.
    failure : Issue or None
        The finding for a failed publication.
    exception : Exception or None
        The exception behind *failure*.
    """

    report_path: Path | None = None
    yaml_path: Path | None = None
    evidence_dir: Path | None = None
    cleanup_issue: Issue | None = None
    failure: Issue | None = None
    exception: Exception | None = None

    @property
    def written(self) -> bool:
        """Whether the outputs were published."""
        return self.report_path is not None


def publication_issue(exc: BaseException, *, write: bool) -> Issue:
    """Return the finding for a publication stopped by *exc*.

    *write* says that writing the files failed, rather than rendering them.
    """
    notes = [str(note) for note in getattr(exc, "__notes__", ())]
    message = "; ".join([str(exc) or type(exc).__name__, *notes])
    if not write:
        message = f"Publishing the validation outputs failed: {type(exc).__name__}: {message}"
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


def _cleanup_issue(result: ABCPipelineResult) -> Issue | None:
    """Return the warning for a workspace left behind, or ``None``."""
    if not result.cleanup_warning:
        return None
    evidence_note = (
        f" Evidence preserved at: {result.evidence_dir}" if result.evidence_dir else ""
    )
    return Issue(
        phase="C",
        severity=SEVERITY_WARNING,
        code="validator.cleanup_warning",
        message=f"{result.cleanup_warning}{evidence_note}",
        category="PIPELINE",
        rule_id="cleanup_warning",
    )


def publish(report: ValidationReport) -> PublicationResult:
    """Write the outputs of *report* beside its input, and say what happened.

    *report* must come from :func:`~supy.data_model.validation.engine.validate`
    with ``render_document=True``. A failure is returned, not raised, and
    leaves the earlier outputs as they were, unless restoring them also
    failed, which its message says; an interruption propagates. A
    report whose run stopped before any document existed publishes nothing,
    which is not a failure.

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
        return PublicationResult(
            failure=publication_issue(report._document_error, write=False),
            exception=report._document_error,
        )
    document = report._document
    if document is None and report._stopped_early:
        return PublicationResult()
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
        return PublicationResult(
            evidence_dir=getattr(exc, "evidence_dir", None),
            failure=publication_issue(exc, write=isinstance(exc, OSError)),
            exception=exc,
        )
    return PublicationResult(
        report_path=result.report_path,
        yaml_path=result.yaml_path,
        evidence_dir=result.evidence_dir,
        cleanup_issue=_cleanup_issue(result),
    )


def _write_missing_phase_report(phase_report: "PhaseReport", mode: str) -> None:
    """Retain typed diagnostics when a rejected input produced no text report."""
    if not Path(phase_report.text_report_path).exists():
        content = f"# Validation Report\n# Mode: {mode}\n\n## ACTION NEEDED\n"
        content += "\n".join(
            f"- [{issue.rule_id or issue.code}] {issue.message}"
            for issue in phase_report.issues
        )
        REPORT_WRITER.write(phase_report.text_report_path, content + "\n")


def create_final_user_files(user_yaml_file: str, source_yaml: str, source_report: str):
    """Create final user-facing files with simple names from intermediate files."""
    import shutil
    import sys

    debug = os.environ.get("SUEWS_DEBUG", "").lower() in ("1", "true", "yes")

    dirname = os.path.dirname(user_yaml_file)
    basename = os.path.basename(user_yaml_file)
    name_without_ext = os.path.splitext(basename)[0]

    final_yaml = os.path.join(dirname, f"updated_{basename}")
    final_report = os.path.join(dirname, f"report_{name_without_ext}.txt")

    if debug:
        print(f"[DEBUG] create_final_user_files called", file=sys.stderr)
        print(f"[DEBUG]   source_report: {source_report}", file=sys.stderr)
        print(f"[DEBUG]   source_report exists: {Path(source_report).exists()}", file=sys.stderr)
        if Path(source_report).exists():
            print(f"[DEBUG]   source_report size: {os.path.getsize(source_report)} bytes", file=sys.stderr)
        print(f"[DEBUG]   final_report: {final_report}", file=sys.stderr)

    # Move/copy intermediate files to final user-facing names
    try:
        if Path(source_yaml).exists():
            shutil.move(source_yaml, final_yaml)  # Move instead of copy

        if Path(source_report).exists():
            if debug:
                print(f"[DEBUG]   Moving report: {source_report} -> {final_report}", file=sys.stderr)
            move_report_with_json(source_report, final_report, final_yaml)
            if debug:
                final_size = os.path.getsize(final_report) if os.path.exists(final_report) else -1
                print(f"[DEBUG]   After move, final_report size: {final_size} bytes", file=sys.stderr)
    except Exception as e:
        if debug:
            print(f"[DEBUG]   Move failed with error: {e}", file=sys.stderr)
        # Fallback to copy if move fails
        try:
            if Path(source_yaml).exists():
                shutil.copy2(source_yaml, final_yaml)
            if Path(source_report).exists():
                if debug:
                    print(f"[DEBUG]   Trying copy fallback for report", file=sys.stderr)
                copy_report_with_json(source_report, final_report, final_yaml)
        except Exception as copy_err:
            if debug:
                print(f"[DEBUG]   Copy also failed: {copy_err}", file=sys.stderr)
            pass  # If all fails, at least return the expected paths

    if debug:
        final_exists = os.path.exists(final_report)
        final_size = os.path.getsize(final_report) if final_exists else -1
        print(f"[DEBUG]   Final state: exists={final_exists}, size={final_size} bytes", file=sys.stderr)

    return final_yaml, final_report


def _run_phase_a(
    user_yaml_file: str,
    standard_yaml_file: str | None,
    uptodate_file: str,
    report_file: str,
    mode: str = "public",
    phase: str = "A",
    silent: bool = False,
    forcing: str = "on",
    *,
    _preloaded_user_data=_PHASE_A_MISSING,
    _preloaded_user_text=_PHASE_A_MISSING,
    _publication_data=_PHASE_A_MISSING,
    _publication_text=_PHASE_A_MISSING,
    _invalid_fields_out: dict[str, Any] | None = None,
    _written_switch_paths: Mapping[str, str] | None = None,
    _planner_skip_reason: str | None = None,
) -> "PhaseReport":
    """Execute internal structure-check stage and parameter updates.

    Returns the structured ``PhaseReport`` from this stage. Use
    ``phase_report.has_errors`` to gate downstream work.
    """
    from .report_schema import (
        Issue,
        JSON_REPORT_WRITER,
        PhaseReport,
        SEVERITY_ERROR,
    )

    if not silent:
        print("Configuration structure check...")

    try:
        with redirect_stdout(io.StringIO()), redirect_stderr(io.StringIO()):
            phase_report = annotate_missing_parameters(
                user_file=user_yaml_file,
                standard_file=standard_yaml_file,
                uptodate_file=uptodate_file,
                report_file=report_file,
                mode=mode,
                phase=phase,
                forcing=forcing,
                detect_nlayer=True,
                _preloaded_user_data=_preloaded_user_data,
                _preloaded_user_text=_preloaded_user_text,
                _publication_data=_publication_data,
                _publication_text=_publication_text,
                _invalid_fields_out=_invalid_fields_out,
                _written_switch_paths=_written_switch_paths,
            )
    except Exception as exc:
        phase_report = PhaseReport(
            phase="A",
            issues=[Issue(
                phase="A",
                severity=SEVERITY_ERROR,
                code=INTERNAL_ERROR,
                message=str(exc),
                category="PIPELINE",
                verdict="incomplete",
                rule_id="pipeline_exception",
            )],
            yaml_in=user_yaml_file,
            yaml_out=uptodate_file,
            text_report_path=report_file,
        )

    # File existence checks remain — they catch IO failures the phase
    # itself did not surface.
    if not os.path.exists(uptodate_file) and not phase_report.has_errors:
        phase_report.issues.append(Issue(
            phase="A",
            severity=SEVERITY_ERROR,
            code=INTERNAL_ERROR,
            message="The structure check did not produce an updated YAML",
            category="PIPELINE",
            rule_id="missing_yaml",
        ))
    elif not phase_report.has_errors:
        with open(uptodate_file, "r", encoding="utf-8", errors="replace") as fh:
            if "Updated YAML" not in fh.read():
                phase_report.issues.append(Issue(
                    phase="A",
                    severity=SEVERITY_ERROR,
                    code=INTERNAL_ERROR,
                    message="Updated YAML output missing expected header",
                    category="PIPELINE",
                    rule_id="malformed_yaml_header",
                ))
    if not os.path.exists(report_file) and not phase_report.has_errors:
        phase_report.issues.append(Issue(
            phase="A",
            severity=SEVERITY_ERROR,
            code=INTERNAL_ERROR,
            message="The structure check did not produce a text report",
            category="PIPELINE",
            rule_id="missing_report",
        ))

    populate_blocked_rules([phase_report])
    if report_file:
        if not Path(uptodate_file).is_file():
            phase_report.yaml_out = None
        if _invalid_fields_out is None and (
            any(is_invalid_field_finding(issue) for issue in phase_report.issues)
            or any(
                rec.get("status") == "blocked"
                for rec in phase_report.rule_evaluations
            )
        ):
            from .renderers import render_text_report
            from .report_schema import ValidationReport

            REPORT_WRITER.write(
                report_file,
                render_text_report(ValidationReport(phases=[phase_report]), mode=mode),
            )
        _write_missing_phase_report(phase_report, mode)
        sync_text_report_stopping_phase(report_file, [phase_report])
        json_path = Path(report_file).with_suffix(".json")
        phase_report.json_report_path = str(json_path)
        JSON_REPORT_WRITER.write(json_path, phase_report)

    if not silent:
        if phase_report.has_errors:
            print("[X] Validation failed!")
            print(f"Report: {report_file}")
            print(f"Updated YAML: {uptodate_file}")
        else:
            print("[OK] Validation completed")

    return phase_report


def _run_phase_b(
    user_yaml_file: str,
    uptodate_file: str,
    standard_yaml_file: str | None,
    science_yaml_file: str,
    science_report_file: str,
    phase_a_report_file: str,
    phase_a_performed: bool = True,
    mode: str = "public",
    phase: str = "B",
    silent: bool = False,
    science_fixes: str = "suggest",
    *,
    _written_switch_paths: Mapping[str, str] | None = None,
    _planner_skip_reason: str | None = None,
) -> "PhaseReport":
    """Execute internal scientific checks and optional scientific fixes.

    Returns the structured ``PhaseReport`` from this stage. Use
    ``phase_report.has_errors`` to gate downstream work.
    """
    from .report_schema import (
        Issue,
        JSON_REPORT_WRITER,
        PhaseReport,
        SEVERITY_ERROR,
    )

    try:
        with redirect_stdout(io.StringIO()), redirect_stderr(io.StringIO()):
            _, phase_report = run_science_check(
                uptodate_yaml_file=uptodate_file,
                user_yaml_file=user_yaml_file,
                standard_yaml_file=standard_yaml_file,
                science_yaml_file=science_yaml_file,
                science_report_file=science_report_file,
                phase_a_report_file=phase_a_report_file,
                phase_a_performed=phase_a_performed,
                mode=mode,
                phase=phase,
                science_fixes=science_fixes,
                written_switch_paths=_written_switch_paths,
                planner_skip_reason=_planner_skip_reason,
            )
    except Exception as exc:
        phase_report = PhaseReport(
            phase="B",
            issues=[Issue(
                phase="B",
                severity=SEVERITY_ERROR,
                code=INTERNAL_ERROR,
                message=str(exc),
                category="PIPELINE",
                verdict="incomplete",
                rule_id="pipeline_exception",
            )],
            yaml_in=uptodate_file,
            yaml_out=science_yaml_file,
            text_report_path=science_report_file,
        )

    # File existence checks remain — they catch IO failures the phase
    # itself did not surface.
    if not os.path.exists(science_report_file):
        phase_report.issues.append(Issue(
            phase="B",
            severity=SEVERITY_ERROR,
            code=INTERNAL_ERROR,
            message="The scientific checks did not produce the expected text report",
            rule_id="missing_report",
        ))
    if science_yaml_file and not os.path.exists(science_yaml_file) and not phase_report.has_errors:
        phase_report.issues.append(Issue(
            phase="B",
            severity=SEVERITY_ERROR,
            code=INTERNAL_ERROR,
            message="The scientific checks did not produce the expected YAML output",
            rule_id="missing_yaml",
        ))

    populate_blocked_rules([phase_report])
    if science_report_file:
        if not science_yaml_file or not Path(science_yaml_file).is_file():
            phase_report.yaml_out = None
        _write_missing_phase_report(phase_report, mode)
        sync_text_report_stopping_phase(science_report_file, [phase_report])
        json_path = Path(science_report_file).with_suffix(".json")
        phase_report.json_report_path = str(json_path)
        JSON_REPORT_WRITER.write(json_path, phase_report)

    if not silent:
        if phase_report.has_errors:
            print("[X] Validation failed!")
            print(f"Report: {science_report_file}")
            if science_yaml_file:
                print(f"Updated YAML: {science_yaml_file}")
        else:
            print("[OK] Scientific checks completed")

    return phase_report


def _run_phase_c(
    input_yaml_file: str,
    pydantic_yaml_file: str,
    pydantic_report_file: str,
    mode: str = "public",
    phase_a_report_file: str | None = None,
    science_report_file: str | None = None,
    phases_run: list[str] | None = None,
    no_action_messages: list[str] | None = None,
    silent: bool = False,
    check_missing_critical_physics: bool = False,
    *,
    _source_label: str | None = None,
    _entry_prepared: bool = False,
    _written_switch_paths: Mapping[str, str] | None = None,
) -> PhaseReport:
    """Execute internal consistency validation and return the structured ``PhaseReport``.

    Calls :func:`validate_phase_c` once (preserving ``_yaml_raw`` completeness
    checks, structured ``ValidationError`` entries, explicit critical-null
    errors, and ``model_fields_set`` defaults without loading
    ``sample_config.yml`` or running Pydantic twice), writes the updated YAML
    with normalised 24-hour and 10-minute profile keys when needed, renders the text report
    directly from structured issues, and writes the JSON sidecar.
    """
    from .consistency_checks import validate_phase_c
    from .renderers import render_text_report
    from .report_schema import JSON_REPORT_WRITER, PhaseReport

    result = validate_phase_c(
        input_yaml_file,
        check_missing_critical_physics=check_missing_critical_physics,
        source_label=_source_label,
        _entry_prepared=_entry_prepared,
        _written_switch_paths=_written_switch_paths,
    )
    phase_report = PhaseReport(
        phase="C",
        issues=result.issues,
        yaml_in=input_yaml_file,
        yaml_out=pydantic_yaml_file,
        text_report_path=pydantic_report_file,
        extra=(
            {"rule_evaluations": [rec.to_dict() for rec in result.rule_evaluations]}
            if result.rule_evaluations
            else {}
        ),
    )

    if pydantic_yaml_file and Path(input_yaml_file).is_file():
        if not result.has_errors and result.raw_data is not None:
            normalised_yaml_data, hourly_keys_normalised = (
                normalise_hourly_profile_keys_in_raw_config(result.raw_data)
            )
            normalised_yaml_data, ten_minute_keys_normalised = (
                normalise_ten_minute_profile_keys_in_raw_config(normalised_yaml_data)
            )
            if hourly_keys_normalised or ten_minute_keys_normalised:
                src_text = None
                if input_yaml_file and Path(input_yaml_file).is_file():
                    src_text = Path(input_yaml_file).read_text(
                        encoding="utf-8", errors="replace"
                    )
                write_yaml_with_standard_header(
                    normalised_yaml_data, pydantic_yaml_file, source_text=src_text
                )
            else:
                copy_yaml_with_standard_header(input_yaml_file, pydantic_yaml_file)
        else:
            copy_yaml_with_standard_header(input_yaml_file, pydantic_yaml_file)

    if pydantic_report_file:
        legacy_consolidation = (
            not result.has_errors
            and phases_run
            and len(phases_run) > 1
            and (
                no_action_messages is not None
                or (phase_a_report_file and os.path.exists(phase_a_report_file))
                or (science_report_file and os.path.exists(science_report_file))
            )
        )
        if legacy_consolidation:
            all_messages = (
                list(no_action_messages)
                if no_action_messages is not None
                else []
            )
            if no_action_messages is None:
                if phase_a_report_file and os.path.exists(phase_a_report_file):
                    all_messages.extend(
                        extract_no_action_messages_from_report(phase_a_report_file)
                    )
                if science_report_file and os.path.exists(science_report_file):
                    all_messages.extend(
                        extract_no_action_messages_from_report(science_report_file)
                    )
            info_lines = [
                f"- {issue.message}"
                for issue in phase_report.issues
                if issue.severity == "INFO"
            ]
            if info_lines:
                all_messages = ["## INFO", *info_lines, *all_messages]
            create_consolidated_report(
                phases_run=phases_run,
                no_action_messages=all_messages,
                final_report_file=pydantic_report_file,
                mode=mode,
            )
            if phase_a_report_file and Path(phase_a_report_file).exists():
                Path(phase_a_report_file).unlink()
            if science_report_file and Path(science_report_file).exists():
                Path(science_report_file).unlink()
        else:
            REPORT_WRITER.write(
                pydantic_report_file,
                render_text_report(phase_report, mode=mode),
            )

        json_path = Path(pydantic_report_file).with_suffix(".json")
        phase_report.json_report_path = str(json_path)
        JSON_REPORT_WRITER.write(json_path, phase_report)

    if not silent:
        if phase_report.has_errors:
            print("[X] Validation failed!")
            print(f"Report: {pydantic_report_file}")
            print(f"Updated YAML: {pydantic_yaml_file}")
        else:
            print("[OK] Validation completed")

    return phase_report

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


def write_yaml_with_standard_header(
    data: object, dest_file: str, *, source_text: str | None = None
) -> None:
    """Serialise normalised YAML data with the standardised processor header."""
    with open(dest_file, "w", encoding="utf-8", newline="\n") as f:
        f.write(render_yaml_with_standard_header(data, source_text=source_text))


def copy_yaml_with_standard_header(source_file: str, dest_file: str) -> None:
    """Copy YAML file and add standardised header."""
    with open(source_file, "r", encoding="utf-8", errors="replace") as f:
        original_content = f.read()

    with open(dest_file, "w", encoding="utf-8", newline="\n") as f:
        f.write(restamp_yaml_header(original_content))


def main():
    """Main entry point for unified SUEWS YAML validation."""
    parser = argparse.ArgumentParser(
        description="SUEWS YAML Configuration Processor",
        formatter_class=argparse.RawDescriptionHelpFormatter,
        epilog="""
Examples:
  suews validate user.yml                # Run full validation (default, public mode)
  suews validate user.yml --mode dev     # Run full validation in dev mode
  python -m supy.data_model.validation.pipeline.orchestrator user.yml --mode public

Modes:
  public: Standard validation mode with user-friendly messaging (default)
  dev:    Developer mode with extended options (available)
        """,
    )

    parser.add_argument("yaml_file", help="Input YAML configuration file")

    parser.add_argument(
        "--mode",
        "-m",
        choices=["public", "dev"],
        default="public",
        help="Processing mode: public (standard validation mode, default) or dev (developer mode with extended options - available)",
    )

    parser.add_argument(
        "--science-fixes",
        choices=["suggest", "apply", "off"],
        default="suggest",
        help="Handle scientific transformations: suggest, apply, or off (default: suggest)",
    )

    args = parser.parse_args()
    user_yaml_file = args.yaml_file
    mode = args.mode
    science_fixes = args.science_fixes

    # Use mode directly - no mapping needed
    internal_mode = mode

    try:
        # Step 1: Validate input file
        entry_text = []
        user_yaml_file = validate_input_file(user_yaml_file, text_out=entry_text)

        print(f"==================================")
        print(f"SUEWS YAML Configuration Processor")
        print(f"==================================")
        print(f"YAML user file: {user_yaml_file}")
        print(
            f"User Mode: {'Developer' if internal_mode.lower() == 'dev' else 'Public'}"
        )
        print(f"==================================")
        print()

        conversion = _convert_staged_input(
            user_yaml_file, _PHASE_A_MISSING, first_phase="A", source_text=entry_text[0]
        )
        if internal_mode.lower() == "public" and conversion.error is None:
            from ..engine import check_public_mode_restrictions

            restrictions_violated = check_public_mode_restrictions(conversion.checked_document)
            # If any restrictions are violated, halt execution
            if restrictions_violated:
                for issue in conversion.entry_issues:
                    print(f"{issue.rule_id or issue.code}: {issue.message}")
                print(
                    "Warning: You selected mode 'public' but your configuration contains developer-only features:"
                )
                for restriction in restrictions_violated:
                    print(f"  - {restriction}")
                print()
                print("Options to resolve:")
                print("  1. Switch to dev mode: --mode dev (when available)")
                print(
                    "  2. Disable developer features in your YAML file and rerun processor:"
                )
                print("     - Set stebbs.enabled = false (if enabled)")
                print("     - Disable snow using the existing setting (if enabled)")
                print()
                print("Processor halted due to mode restrictions")
                return 1

        result = run_pipeline(
            user_yaml_file,
            mode=internal_mode,
            science_fixes=science_fixes,
            progress=print,
            publish_rejected_yaml=True,
            _prepared_conversion=conversion,
        )
        if result.cleanup_warning:
            print(
                "[WARNING] Outputs published; temporary cleanup failed:",
                result.cleanup_warning,
            )
            if result.evidence_dir:
                print("Remaining temporary directory:", result.evidence_dir)
        elif result.evidence_dir:
            print("Validation evidence:", result.evidence_dir)
        print(
            "[X] Validation failed!"
            if result.has_errors
            else "[OK] Validation completed"
        )
        print("Report:", result.report_path)
        if result.yaml_path:
            print("Updated YAML:", result.yaml_path)
        return 1 if result.has_errors else 0

    except ABCPublicationInterrupted as e:
        # Name the recovery locations before the interrupt propagates.
        print(f"[X] {e}")
        for item in e.unrestored:
            recovery = (
                f"previous copy kept at {item.backup}" if item.backup
                else "no previous copy existed; delete it"
            )
            print(f"  {item.path}: {item.error} ({recovery})")
        print("Validation evidence:", e.evidence_dir)
        raise
    except ABCOutputError as e:
        print(f"[X] Output error: {e}")
        print("Validation evidence:", e.evidence_dir)
        return 1
    except FileNotFoundError as e:
        print()
        print(f"[X] File error: {e}")
        return 1
    except OSError as e:
        print()
        print(f"[X] Output error: {e}")
        return 1
    except ValueError as e:
        print()
        print(f"[X] Input error: {e}")
        return 1
    except Exception as e:
        print()
        print(f"[X] Unexpected error: {e}")
        return 1


if __name__ == "__main__":
    exit(main())
