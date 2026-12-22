"""``validate_config`` MCP tool.

Thin wrapper around ``suews validate --dry-run --format json <file>``.
Sandboxes the input path against the per-session project root.

The ``--dry-run`` switch is required to enter the envelope-emitting branch
of the validate CLI; without it the parent click group runs the full
pipeline and writes a report file rather than emitting JSON on stdout.
``--format`` must precede the positional file because ``[FILES]...`` is a
greedy variadic.
"""

from __future__ import annotations

from typing import Any, Optional

from ..backend import (
    ProjectRoot,
    SUEWSMCPError,
    SUEWSMCPSandboxError,
    run_suews_cli,
)


def validate_config(
    config_path: str,
    project_root: Optional[str] = None,
    explain: bool = True,
) -> dict[str, Any]:
    """**Run this every time you finish a Write to a config file** — it
    catches structural and critical-physics errors before the agent
    commits to a long narrative answer (gh#1407, gh#1409).

    What is checked (gh#1409)
    -------------------------
    Wraps ``suews validate --dry-run --format json``, which runs the same
    validation engine as ``suews validate`` without writing files
    (gh#2680): the file is read once, converted in memory if it carries an
    older ``schema_version``, and checked by the structural, scientific and
    model checks in the engine's order. It catches:

    - **Structural** errors: unreadable YAML, an unknown or newer
      ``schema_version``, a value written in two places, and every
      required field under ``model.physics`` (``net_radiation``,
      ``emissions``, ``storage_heat``, ...) not declared in the YAML.
    - **Scientific** rules (vertical-layer dimensions, SPARTACUS/STEBBS/
      irrigation/land-cover/geographic consistency, public-mode feature
      restrictions), reported as errors or as advisory warnings.
    - **Model** errors from loading the configuration, as
      ``SUEWSConfig.from_yaml`` does: keys the current schema does not
      know, wrong types, out-of-range values and site-level critical nulls
      (LAI parameters when vegetated surfaces are active, ``conductance.*``
      when any vegetation is present, ``bldgh`` / ``faibldg`` when
      buildings are present). A value the loader can read
      (for example the quoted number ``"300"``) is accepted, as loading
      accepts it.

    A file that is missing, cannot be read, is not UTF-8 text or cannot
    be parsed is reported by the command like any other finding (for
    example ``FILE_NOT_FOUND`` with ``rule_id`` ``file_not_found``), so the
    envelope says what to fix (gh#2874). A path, or a forcing file the
    configuration names, outside the project root, and a document with
    unsafe aliases or a duplicated key, are refused by the tool itself.

    Each entry of ``errors`` and ``warnings`` is one finding: its ``file``,
    the integer ``code`` and ``code_name``, the ``message``, ``severity``,
    ``rule_id``, the problem's ``issue_code`` and the ``yaml_path`` it is
    about. ``data.files`` holds one record per file with its ``verdict``,
    ``findings`` and ``rule_evaluations`` (one record per rule).

    What is **not** checked by default: forcing-file content (run
    ``suews validate --dry-run --forcing on <path>`` from the CLI) or runtime
    numerical issues (overflow, divergence). For generated output files or
    end-to-end execution, run ``suews validate <path>`` or ``suews run``.

    Parameters
    ----------
    config_path
        Path to the YAML config (relative to the project root or absolute).
    project_root
        Override the per-session project root for this call. Defaults to
        the value resolved from ``SUEWS_MCP_PROJECT_ROOT``.
    explain
        Reserved for future use. Currently the CLI always emits the full
        envelope; the flag is accepted so MCP clients can plan for the
        upcoming behaviour.

    Returns
    -------
    dict
        The CLI's JSON envelope verbatim, or an error envelope generated
        locally when the tool refuses the path or document, or the process
        cannot be run.
    """
    try:
        root = ProjectRoot(project_root)
        # The command judges the name as given (a link's own name, a link
        # whose target does not exist), as when it is typed.
        given = root.locate(config_path)
        path = root.resolve(config_path)
        # A file the command cannot read is a finding in its envelope; the
        # dry run reads no forcing file, so only confinement is checked here.
        root.check_config(path, defer_document_errors=True)
    except (SUEWSMCPSandboxError, OSError) as exc:
        return _error_envelope(str(exc), command=f"suews validate {config_path}")

    try:
        return run_suews_cli(
            "validate",
            ["--dry-run", "--format", "json", str(given)],
            project_root=root.root,
        )
    except SUEWSMCPError as exc:
        return _error_envelope(
            str(exc), command=f"suews validate --dry-run --format json {given}"
        )


def _error_envelope(message: str, command: str) -> dict[str, Any]:
    """Build a tool-side error envelope when the subprocess never ran.

    We import :mod:`supy.cmd.json_envelope` lazily so this module remains
    importable even in a context where supy isn't installed (for unit
    testing the sandbox guard).
    """
    try:
        from supy.cmd.json_envelope import Envelope

        return Envelope.error(errors=[message], command=command).to_dict()
    except ImportError:
        return {
            "status": "error",
            "data": {},
            "errors": [{"message": message}],
            "warnings": [],
            "meta": {"command": command},
        }
