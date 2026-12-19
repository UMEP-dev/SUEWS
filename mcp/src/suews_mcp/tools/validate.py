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
    SUEWSMCPDocumentPreflightError,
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

    Envelope shape (gh#2874)
    ------------------------
    Every entry in top-level ``errors`` and ``warnings`` carries the canonical
    finding fields (``rule_id``, ``severity``, ``message``, ``yaml_path``,
    ``site_gridid``, ``site_index``, ``category``, ``suggested_value``,
    ``applied_fix``, ``verdict``, and optional ``also_reported_by`` /
    ``blocked_rules``) together with ``file``, integer ``code``
    (``ErrorCode``), ``code_name``, and the registered problem code in
    ``issue_code``. Location uses ``yaml_path`` only (``hint``,
    ``schema_path``, ``field``, ``path``, ``location``, and ``details`` are
    omitted). Each entry in ``data.files`` exposes ``verdict``, ``findings``,
    and ``rule_evaluations`` consistently with the Python
    ``ValidationReport``, full CLI, and JSON sidecar, distinguishing checks
    that never ran from a clean report.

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
        The CLI's JSON envelope verbatim (with unified ``errors``/``warnings``
        entries and ``data.files[].rule_evaluations``); in-sandbox document
        preflight refusals (decode, read, or bounded-YAML admission errors)
        return the same unified dry-run shape, while path-confinement
        violations and subprocess launch failures return the local MCP error
        envelope.
    """
    try:
        root = ProjectRoot(project_root)
        path = root.resolve(config_path)
    except (SUEWSMCPSandboxError, OSError) as exc:
        return _error_envelope(str(exc), command=f"suews validate {config_path}")

    command = f"suews validate --dry-run --format json {path}"
    try:
        root.check_config(path, defer_document_shape=True)
    except SUEWSMCPDocumentPreflightError as exc:
        preflight = _preflight_validation_envelope(exc, file=path, command=command)
        if preflight is not None:
            return preflight
        return _error_envelope(str(exc), command=f"suews validate {config_path}")
    except (SUEWSMCPSandboxError, OSError) as exc:
        return _error_envelope(str(exc), command=f"suews validate {config_path}")

    try:
        return run_suews_cli(
            "validate",
            ["--dry-run", "--format", "json", str(path)],
            project_root=root.root,
        )
    except SUEWSMCPError as exc:
        return _error_envelope(str(exc), command=command)


def _preflight_validation_envelope(
    exc: SUEWSMCPDocumentPreflightError, *, file: Any, command: str
) -> dict[str, Any] | None:
    """Return a unified validate dry-run envelope for in-sandbox document refusals.

    Only :class:`SUEWSMCPDocumentPreflightError` (read, UTF-8 decode, or
    bounded-YAML admission errors raised while loading the config file itself)
    enters this helper; path-confinement and forcing-reference resolution
    errors raise plain :class:`SUEWSMCPSandboxError` and stay on the local
    sandbox error envelope. Delegates to
    ``supy.cmd.validate_config._preflight_refusal_envelope`` so findings,
    ``ErrorCode``, paths, verdicts, and blocked ``rule_evaluations`` match
    ``suews validate --dry-run --format json`` without invoking the CLI
    subprocess or constructing unsafe YAML (gh#2874).
    """
    cause = exc.__cause__
    if cause is None or isinstance(cause, SUEWSMCPSandboxError):
        return None
    try:
        from supy.cmd.validate_config import (  # ruff: ignore[import-outside-top-level]
            _preflight_refusal_envelope,
        )
    except ImportError:
        return None
    return _preflight_refusal_envelope(cause, file=file, command=command)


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
