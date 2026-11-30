:doc-source: hand-written
:orphan:

JSON Output Format
==================

The ``suews`` command-line interface provides structured JSON output designed for easy integration with CI/CD tools,
command-line utilities, and automation scripts.

Overview
--------

Every ``suews`` subcommand that supports ``--format json`` writes a single JSON object (the "envelope") to stdout.
Which subcommands accept the option, and every other flag, is listed in the generated :ref:`api_command_line` reference.
One ``--format json`` is not an envelope switch: for ``suews schema export`` it selects the file format of the exported
schema, which is written without an envelope.
The envelope has the same top-level shape for every command; only the ``data`` payload is command-specific:

- ``status``: ``"success"`` (no errors or warnings), ``"warning"`` (warnings but no errors) or ``"error"`` (any error)
- ``data``: the command-specific payload
- ``errors``: a list of error objects, each with at least a ``message``
- ``warnings``: a list whose items are either plain strings or objects; consumers should handle both forms
- ``meta``: provenance (schema version, SUEWS/SuPy versions, git commit, command, start and end times)

The envelope is built in one place, ``src/supy/cmd/json_envelope.py``, whose module docstring states the shape
and the status rules above.

Basic Usage
-----------

.. code-block:: bash

    # Read-only check of one file (no files are written)
    suews validate --dry-run --format json config.yml

    # Full validation pipeline with JSON output (writes a report and an updated YAML)
    suews validate --format json config.yml

    # Read-only check of several files at once, piped to jq
    suews validate -p C --dry-run --format json *.yml | jq '.data'

A dry run without ``-p`` checks exactly one file. Checking several files in one call needs ``-p C --dry-run``;
passing ``-p`` prints a ``DEPRECATED:`` notice to stderr (stdout stays valid JSON), because the phase selector is
planned for removal in the next formal release.

Output Structure
----------------

Envelope
~~~~~~~~

The top-level structure shared by all commands (the values are illustrative):

.. code-block:: text

    {
      "status": "error",
      "data": {...},
      "errors": [...],
      "warnings": [...],
      "meta": {
        "schema_version": "<current schema version>",
        "suews_version": "<installed SuPy version>",
        "supy_version": "<installed SuPy version>",
        "git_commit": "<short commit hash, or null>",
        "command": "suews validate --dry-run --format json config.yml",
        "started_at": "2026-01-01T12:00:00Z",
        "ended_at": "2026-01-01T12:00:01Z"
      }
    }

``meta.schema_version`` is the YAML configuration schema version of the installed SuPy (``CURRENT_SCHEMA_VERSION``).
``meta.suews_version`` and ``meta.supy_version`` both carry the installed SuPy version.
``meta.git_commit`` is ``null`` when the commit cannot be determined.
For a dry run, ``meta.command`` is built from the process arguments, so it may show the full path of the ``suews``
entry-point script rather than the bare command name. For the full pipeline it is a summary
(``suews validate -p <pipeline> <file> --format json``) that omits other options.

File Validation Results
~~~~~~~~~~~~~~~~~~~~~~~

For a dry run (``suews validate --dry-run --format json FILE`` or ``suews validate -p C --dry-run --format json FILES``),
``data`` holds one entry per file and a readiness verdict:

.. code-block:: json

    {
      "schema_version": null,
      "files": [
        {"file": "path/to/config.yml", "valid": false, "error_count": 2, "verdict": "cannot_run"}
      ],
      "is_valid": false,
      "verdict": "cannot_run"
    }

``data.schema_version`` echoes ``--schema-version`` and is ``null`` when that option is not given.
``verdict`` is the readiness verdict of the unified validator (for example ``config_runnable``, ``partial`` or
``cannot_run``). The single-file dry run (no ``-p``) runs the full read-only checks but leaves out forcing checks
unless ``--forcing on`` is passed, so it does not report ``run_ready`` without it; with ``--forcing on``, SuPy log
lines currently appear on stdout before the envelope, so parse from the first ``{``. The multi-file ``-p C`` dry run
checks the schema and model contract only, never checks forcing (``--forcing`` is ignored there) and reports
``partial`` for a file that passes; run the single-file form on each file when the full checks are needed.

Each error in the top-level ``errors`` list names the file it belongs to. For example, a configuration whose
building fraction is positive but whose ``bldgh`` is missing gives (``message`` shortened here):

.. code-block:: json

    {
      "file": "bad.yml",
      "message": "SUEWS Configuration Validation Error: ... land_cover.bldgs: bldgh is None but bldgs.sfr=0.38 > 0 ...",
      "schema_path": "bad.yml",
      "hint": "SUEWS Configuration Validation Error: ... land_cover.bldgs: bldgh is None but bldgs.sfr=0.38 > 0 ...",
      "code": 1001,
      "code_name": "VALIDATION_FAILED",
      "severity": "ERROR"
    }

``hint`` repeats ``message``. ``code``, ``code_name``, ``severity``, ``site_gridid``, ``site_index``, ``issue_code``
and ``phase`` are present only when the validator supplied them. Warning objects use the same fields; for the same
file, a warning carries ``"issue_code": "A.MISSING_PARAM"`` and
``"schema_path": "sites[0].properties.land_cover.bldgs.bldgh"``.

Error Codes
-----------

On the dry-run path, the integer ``code`` and its ``code_name`` come from the ``ErrorCode`` enumeration in
``src/supy/cmd/json_output.py``:

.. list-table:: Error Code Reference
   :header-rows: 1
   :widths: 20 40 40

   * - Code
     - Name
     - Description
   * - 1001
     - VALIDATION_FAILED
     - General validation failure
   * - 1002
     - MISSING_REQUIRED_FIELD
     - A required field is missing
   * - 1003
     - INVALID_VALUE
     - Value is outside valid range or invalid
   * - 1004
     - TYPE_ERROR
     - Value has wrong type
   * - 1005
     - PHYSICS_INCOMPATIBLE
     - Physics options are incompatible
   * - 1006
     - SCIENTIFIC_INVALID
     - Scientific validation failed
   * - 2001
     - FILE_NOT_FOUND
     - Configuration file not found
   * - 2002
     - FILE_READ_ERROR
     - Error reading file
   * - 2003
     - FILE_WRITE_ERROR
     - Error writing file
   * - 2004
     - INVALID_YAML
     - YAML syntax error
   * - 3001, 3002, 3003
     - PHASE_A_FAILED, PHASE_B_FAILED, PHASE_C_FAILED
     - Legacy phase failures (deprecated with the phase selector)
   * - 3004
     - PROCESSING_ERROR
     - Processing error
   * - 4001
     - SCHEMA_VERSION_MISMATCH
     - The configuration targets a different schema version
   * - 4002
     - MIGRATION_FAILED
     - Schema migration failed
   * - 4003
     - SCHEMA_NOT_FOUND
     - Requested schema version not found

Pipeline Results
----------------

When the full validation pipeline runs (``suews validate --format json config.yml``), ``data``
carries the phase-by-phase report, the readiness verdict and the paths the pipeline wrote:

.. code-block:: text

    {
      "validation_report": {...},
      "verdict": "run_ready",
      "report_file": "/path/to/report_config.txt",
      "updated_yaml": "/path/to/updated_config.yml",
      "phases_run": ["A", "B", "C"]
    }

``report_file`` and ``updated_yaml`` are absolute paths in the directory of the input file. The pipeline also writes
``report_config.json`` beside ``report_config.txt``. ``updated_yaml`` is ``null`` when no
updated YAML was produced, and ``data`` gains ``evidence_dir`` when the pipeline kept per-phase evidence.
Pipeline errors and warnings appear in the top-level ``errors`` and ``warnings`` lists with ``phase``, ``code``,
``message``, ``severity`` and ``yaml_path`` fields. If the pipeline cannot start (for example the YAML cannot be read),
the envelope is an error whose ``errors`` hold only ``message`` and a string ``code``, and whose ``data`` holds a
``verdict`` (``cannot_run`` or ``incomplete``), usually the ``file`` and any context for that failure, but no
``validation_report``, report paths or ``phases_run``. Here ``code`` is a string identifier such as
``A.RENAMED_PARAM`` or ``LAND_COVER.LAND_COVER_EVETR``, not an integer from the table above.

CI/CD Integration
-----------------

GitHub Actions Example
~~~~~~~~~~~~~~~~~~~~~~

Process JSON output in GitHub Actions:

.. code-block:: yaml

    - name: Validate configurations
      id: validate
      run: |
        suews validate -p C --dry-run --format json test/*.yml > results.json || true

        # Parse results with Python
        python -c "
        import json
        import sys

        with open('results.json') as f:
            envelope = json.load(f)

        # Create GitHub annotations
        for error in envelope['errors']:
            print(f\"::error file={error.get('file', '')}::{error['message']}\")

        # Exit with proper code
        sys.exit(0 if envelope['data']['is_valid'] else 1)
        "

Jenkins Example
~~~~~~~~~~~~~~~

Use in Jenkins pipeline:

.. code-block:: groovy

    stage('Validate') {
        steps {
            script {
                def result = sh(
                    script: 'suews validate -p C --dry-run --format json *.yml || true',
                    returnStdout: true
                )
                def json = readJSON text: result

                if (json.status == 'error') {
                    def invalid = json.data.files.findAll { !it.valid }.size()
                    error "Validation failed: ${invalid} files invalid"
                }
            }
        }
    }

Command-Line Processing
-----------------------

Using jq
~~~~~~~~

Extract specific information with jq:

.. code-block:: bash

    # Overall result
    suews validate -p C --dry-run --format json *.yml | jq '.data.is_valid'

    # List invalid files
    suews validate -p C --dry-run --format json *.yml | \
      jq '.data.files[] | select(.valid == false) | .file'

    # Count errors by type
    suews validate -p C --dry-run --format json *.yml | \
      jq '[.errors[].code_name // "UNCODED"] | group_by(.) | map({(.[0]): length}) | add'

Using Python
~~~~~~~~~~~~

Process results in Python:

.. code-block:: python

    import json
    import subprocess

    # Run validation
    result = subprocess.run(
        ["suews", "validate", "--dry-run", "--format", "json", "config.yml"],
        capture_output=True,
        text=True,
    )

    # Exit code 2 is a usage error: stdout then holds no envelope
    if result.returncode == 2:
        raise SystemExit(result.stdout + result.stderr)

    # Parse output
    envelope = json.loads(result.stdout)

    # Check the result
    if envelope["data"]["is_valid"]:
        print("[OK] All configurations valid")
    else:
        # Process errors
        for error in envelope["errors"]:
            name = error.get("code_name", "ERROR")
            print(f"[X] {error.get('file', '')}: [{name}] {error['message']}")

Exit Codes
----------

``suews validate`` uses these exit codes:

- ``0``: success -- every file is valid, or the pipeline reported no errors
- ``1``: failure -- validation errors were found, or the pipeline could not run; an envelope is still written
- ``2``: usage error -- for example a file that does not exist, several files without ``-p C --dry-run``, or
  ``--dry-run`` with a pipeline other than ``C`` or ``ABC``; no envelope is written to stdout

Best Practices
--------------

1. **Check the exit code first**: on exit code ``2`` stdout holds no envelope
2. **Always check the status field**: ``status`` is ``"error"`` whenever ``errors`` is non-empty
3. **Parse error codes**: Use ``code`` or ``code_name`` for automated handling, but allow for errors without them
4. **Check metadata**: Use ``meta.schema_version`` and ``meta.supy_version`` for compatibility checks
5. **Handle missing fields**: Optional error fields may be absent
6. **Use timestamps**: ``meta.started_at`` and ``meta.ended_at`` record when validation ran
