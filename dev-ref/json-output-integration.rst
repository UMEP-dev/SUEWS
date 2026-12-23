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

    # Read-only check of several files at once
    suews validate --dry-run --format json *.yml > results.json

``--dry-run`` accepts one or more ``.yml``/``.yaml`` files without writing any
files to disk. Writing mode (without ``--dry-run``) takes a single file.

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
(``suews validate <file> --format json``) that omits other options.

Dry-run results
~~~~~~~~~~~~~~~

For a dry run (``suews validate --dry-run --format json FILES...``), ``data`` holds one entry per file and the overall
readiness verdict (``findings`` and ``rule_evaluations`` left out here):

.. code-block:: text

    {
      "schema_version": null,
      "files": [
        {
          "file": "path/to/config.yml",
          "valid": false,
          "error_count": 1,
          "verdict": "cannot_run",
          "findings": [...],
          "rule_evaluations": [...]
        }
      ],
      "is_valid": false,
      "verdict": "cannot_run"
    }

- ``schema_version`` echoes ``--schema-version`` and is ``null`` when that option is not given.
- ``verdict`` is the worst verdict among the files, in the order ``incomplete``, ``cannot_run``, ``partial``,
  ``config_runnable``, ``run_ready``.
- ``valid`` and ``is_valid`` only say that no blocking error was found. They are ``true`` for ``partial``, which a dry
  run reports when ``--schema-version`` names an older schema and only the structure of the file was checked.
- Forcing checks are left out unless ``--forcing on`` is given, so the best verdict is otherwise ``config_runnable``.
- A file that is missing or cannot be read has its own entry and error; the other files are still checked.

The keys of a finding and of a rule evaluation, and what each verdict means, are described for users in
`Validation Tool Reference <https://docs.suews.io/latest/inputs/yaml/validation.html>`_, the page
``docs/source/inputs/yaml/validation.rst``. They are built by ``Issue.to_dict`` in
``src/supy/data_model/validation/pipeline/report_schema.py`` and ``RuleEvaluationRecord.to_dict`` in
``src/supy/data_model/validation/catalogue/rules_core.py``.

Full command results
~~~~~~~~~~~~~~~~~~~~

For the full command (``suews validate --format json config.yml``), ``data`` holds the report and the paths written:

.. code-block:: text

    {
      "file": "config.yml",
      "validation_report": {
        "overall_status": "WARNING",
        "verdict": "run_ready",
        "findings": [...],
        "rule_evaluations": [...]
      },
      "findings": [...],
      "verdict": "run_ready",
      "report_file": "/path/to/report_config.txt",
      "updated_yaml": "/path/to/updated_config.yml"
    }

- ``validation_report`` is identical to the content of ``report_config.json``, which is written beside
  ``report_config.txt``. Its ``overall_status`` is ``PASSED``, ``WARNING`` or ``FAILED``.
- ``findings`` and ``verdict`` repeat the values in ``validation_report``.
- ``report_file`` and ``updated_yaml`` are absolute paths in the directory of the input file, or ``null`` when the file
  was not written. Both are ``null`` when the input cannot be read as YAML; only ``updated_yaml`` is ``null`` when the
  file is read but refused as a whole, for example for an unknown ``schema_version`` label.
- ``evidence_dir`` is added when an output file could not be written and the command kept what it had produced.
- ``unrestored_outputs`` is added when writing the output files was interrupted. It lists the earlier files that could not
  be put back, and is empty when all of them were.

The keys are the same when validation fails, including when the file does not exist.

Errors and warnings
~~~~~~~~~~~~~~~~~~~

The top-level ``errors`` list holds the blocking findings, and ``warnings`` the findings of severity ``WARNING`` that do
not block. Suggestions, notes and applied fixes appear in ``findings`` only. Each entry is the finding itself with the
file it belongs to and an integer error code. For example, a configuration with buildings but no ``bldgh`` gives:

.. code-block:: json

    {
      "code": 1003,
      "rule_id": "land_cover",
      "severity": "ERROR",
      "message": "sites[0] (KCL), land_cover.bldgs: bldgh is None but bldgs.sfr=0.38 > 0",
      "yaml_path": "sites[0].properties.land_cover.bldgs.bldgh",
      "site_gridid": 1,
      "site_index": 0,
      "category": "LAND_COVER",
      "suggested_value": null,
      "applied_fix": false,
      "verdict": "needs_input",
      "also_reported_by": ["schema_completeness"],
      "file": "config.yml",
      "code_name": "INVALID_VALUE",
      "issue_code": "field.missing"
    }

.. important::

   ``code`` differs between the two places. In ``errors`` and ``warnings`` it is an integer from the table below, and the
   problem code is in ``issue_code``. In ``findings``, ``code`` is the problem code itself, such as ``field.missing``.

The integer code is broad: use it to tell a file problem from a configuration problem, and use ``issue_code`` or
``rule_id`` to tell one configuration problem from another.

Error Codes
-----------

The integer ``code`` and its ``code_name`` come from the ``ErrorCode`` enumeration in ``src/supy/cmd/json_output.py``:

.. include:: _generated/error_codes_table.rst.inc

CI/CD Integration
-----------------

A check should pass only when the verdict is ``config_runnable`` or ``run_ready``. The exit code alone is not enough,
because ``partial`` also exits with ``0``. Three habits keep a failure visible:

- Save the output to a file before reading it. In ``suews validate ... | jq ...`` the shell returns the exit code of
  ``jq``, so a filter that works hides a validation that failed.
- Test the verdict in the last command of the step, or exit from it explicitly.
- Expect no JSON after a usage error (exit code ``2``). Every example below fails in that case too.

GitHub Actions Example
~~~~~~~~~~~~~~~~~~~~~~

The shortest check stops at whichever command fails first:

.. code-block:: yaml

    - name: Validate configurations
      run: |
        suews validate --dry-run --format json configs/*.yml > results.json
        jq -e '.data.verdict == "config_runnable" or .data.verdict == "run_ready"' results.json

To show each error as an annotation as well, let the first step continue and decide in Python:

.. code-block:: yaml

    - name: Validate configurations
      run: suews validate --dry-run --format json configs/*.yml > results.json || true

    - name: Report the result
      shell: python
      run: |
        import json
        import sys

        def escape(text):
            return text.replace("%", "%25").replace("\r", "%0D").replace("\n", "%0A")

        with open("results.json", encoding="utf-8") as f:
            envelope = json.load(f)

        for error in envelope["errors"]:
            print(f"::error::{escape(error['file'] + ': ' + error['message'])}")

        verdict = envelope["data"]["verdict"]
        print(f"Verdict: {verdict}")
        sys.exit(0 if verdict in {"config_runnable", "run_ready"} else 1)

The first step hides the exit code on purpose. The second step fails on any other verdict, and also when
``results.json`` holds no JSON.

Jenkins Example
~~~~~~~~~~~~~~~

``readJSON`` comes from the Pipeline Utility Steps plugin:

.. code-block:: groovy

    stage('Validate') {
        steps {
            script {
                sh 'suews validate --dry-run --format json configs/*.yml > results.json || true'
                def json = readJSON file: 'results.json'
                def verdict = json.data.verdict

                if (!(verdict in ['config_runnable', 'run_ready'])) {
                    def failed = json.data.files.findAll {
                        !(it.verdict in ['config_runnable', 'run_ready'])
                    }
                    error "Validation gave ${verdict} for: ${failed.collect { it.file }.join(', ')}"
                }
            }
        }
    }

Command-Line Processing
-----------------------

Using jq
~~~~~~~~

Save the result once, then ask as many questions as you need:

.. code-block:: bash

    suews validate --dry-run --format json *.yml > results.json

    # Overall verdict
    jq -r '.data.verdict' results.json

    # Files that did not pass, with their verdicts
    jq -r '.data.files[]
           | select(.verdict != "config_runnable" and .verdict != "run_ready")
           | "\(.verdict)  \(.file)"' results.json

    # Count the errors by problem code (returns {} when there are none)
    jq '[.errors[].issue_code] | group_by(.) | map({(.[0]): length}) | add // {}' results.json

    # Exit code 0 only when every file passed
    jq -e '.data.verdict == "config_runnable" or .data.verdict == "run_ready"' results.json

Using Python
~~~~~~~~~~~~

Process results in Python:

.. code-block:: python

    import json
    import subprocess
    import sys

    result = subprocess.run(
        ["suews", "validate", "--dry-run", "--format", "json", "config.yml"],
        capture_output=True,
        text=True,
    )

    # Exit code 2 is a usage error: there is no JSON to read
    if result.returncode == 2:
        sys.exit(result.stdout + result.stderr)

    envelope = json.loads(result.stdout)

    for error in envelope["errors"]:
        print(f"[X] {error['file']}: [{error['issue_code']}] {error['message']}")

    verdict = envelope["data"]["verdict"]
    print(f"Verdict: {verdict}")
    sys.exit(0 if verdict in {"config_runnable", "run_ready"} else 1)

Exit Codes
----------

``suews validate`` uses these exit codes:

- ``0``: no blocking error; the verdict is ``run_ready``, ``config_runnable`` or ``partial``
- ``1``: a blocking error, a rule that could not finish, an output file that could not be written, or an input file that
  is missing or cannot be read; the JSON is still written
- ``2``: usage error, for example no file, an unknown option, or several files without ``--dry-run``; stdout holds no
  JSON, only a plain-text message at most

Best Practices
--------------

1. **Decide on** ``data.verdict``: ``status`` is ``"success"`` or ``"warning"`` for ``partial`` too
2. **Check for exit code 2 before parsing**: stdout then holds no JSON
3. **Match on** ``issue_code`` **or** ``rule_id``, **not on** ``message``: the wording of messages can change
4. **Allow for missing keys**: some finding keys, such as ``changes`` and ``source``, are present only when they apply
5. **Check metadata**: use ``meta.schema_version`` and ``meta.supy_version`` for compatibility checks
6. **Use** ``meta.ended_at`` **to date a result**: in a dry run ``meta.started_at`` is also taken at the end
