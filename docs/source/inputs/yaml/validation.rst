:doc-source: hand-written

.. _validation:

Validation Tool Reference
=========================

The ``suews validate`` command checks SUEWS YAML configuration files. It
reports every problem it finds, says whether the configuration can run, and
writes a checked copy of the configuration beside the report. Scientific
initialisation changes are only made when you ask for them, all together or one
by one.

What the Validator Does
-----------------------

``suews validate`` runs the unified SUEWS validator. Every check and fix it
applies is an entry in the validator's rule catalogue, listed with its
blocking class, fix policy and the configuration paths it reads and writes in
the :ref:`validation_rulebook`, which is generated from the catalogue in SuPy.
The rules fall into three groups, and by default all three run, so that one
report covers them all:

- **Structural checks**: find unknown and outdated parameter names, missing
  critical physics options and omitted parameters directly against the
  ``SUEWSConfig`` schema, and check the forcing data (see
  :doc:`/inputs/forcing-data` for forcing data validation details).
- **Scientific checks**: cover physics options, land-cover fractions,
  geography, irrigation, STEBBS, radiation, albedo, emissivity, and
  forcing-height consistency. Scientific initialisation transformations are
  suggestions by default (see `Scientific Fix Policy`_).
- **Model checks**: load the resulting configuration into the SUEWS data model,
  which refuses unknown names and values that the model cannot use.

An unknown or outdated name is listed as a warning by the structural checks and
refused as an error by the model checks. A value written under its outdated name
may also be listed as missing: correct the name rather than adding the parameter
again.

A missing parameter that the run needs is an error too, even when the file has
other errors. But while the model checks refuse something that can decide which
parameters are needed, such as the name or the value of a physics option, a
land-cover fraction or a whole block, any missing parameter may be listed only as
a warning. So correct the errors first and validate again.

If you omit ``model.physics.net_radiation`` or remove ``stability: CN98`` from
``model.physics`` in the packaged sample, ``suews validate`` reports an error.
The :ref:`required physics options <yaml_file_validation>` must
appear in the YAML even when SuPy supplies defaults on loading the file.
:meth:`~supy.SUEWSSimulation.check_readiness` checks the loaded simulation,
including those defaults, so it can pass even when the file fails validation.

The per-surface ``waterdist`` rules are set out in :ref:`waterdist_yaml_rules`:
when a ``waterdist`` block is present, an active surface (``sfr > 0``) must supply
all its applicable destinations summing to ``1.0``, and an explicit ``0.0`` in an
inapplicable slot is normalised to absent at YAML load.

Validation ends in a readiness verdict. Two verdicts mean that nothing blocks
the configuration:

- ``config_runnable``: every configuration rule that applies has completed and
  no blocking issue remains, but run-time checks were left out or could not run.
- ``run_ready``: ``config_runnable`` plus the run-time checks on the forcing
  data, the run period and the backend, all completed without blocking errors.
  ``suews validate`` takes no saved state, so it cannot check a run that
  continues from one: see :ref:`validation-rulebook-saved-states`.

The other three mean that the configuration has not passed:

- ``cannot_run``: at least one blocking error remains, including when
  ``--stop-on-error`` ended the run at that error.
- ``incomplete``: a rule could not finish, the output files could not be written,
  or a name given with ``--accept`` matched no suggestion in a file that could be
  read.
- ``partial``: only part of the configuration checks ran, and those found no
  blocking error. ``suews validate`` is not expected to end this way. If it
  does, the configuration has not passed, although the exit code is ``0``, so
  scripts should read the verdict (see `CI/CD Integration`_).

Which findings block is set by each rule's blocking class and the validation
mode (selected with ``--mode``; see :ref:`api_command_line` for the CLI options
and defaults); :ref:`validation-rulebook-levels` explains the classes.

Basic Usage
-----------

.. code-block:: bash

    # Validate one configuration and write updated_config.yml,
    # report_config.txt and report_config.json beside it
    suews validate config.yml

    # Apply scientific initialisation updates to the output YAML
    suews validate --science-fixes apply config.yml

    # Run scientific checks without suggestions or scientific updates
    suews validate --science-fixes off config.yml

    # Apply one suggestion, by the name that the report gives it
    suews validate --accept "sites[0].initial_states.grass.alb_id" config.yml

    # Read-only in-memory validation of one file; no files are written
    suews validate --dry-run config.yml

    # Read-only validation including the forcing-file checks
    suews validate --dry-run --forcing on config.yml

    # Stop once a group of checks (structural, scientific or model) has
    # reported a blocking error, instead of running all of them
    suews validate --stop-on-error config.yml

Whether the forcing data are checked, and so which verdict you can reach,
depends on how you validate:

- ``suews validate config.yml`` checks the forcing data and can report
  ``run_ready``. With ``--forcing off`` the best verdict is
  ``config_runnable``.
- ``suews validate --dry-run config.yml`` skips the forcing checks, so the
  best verdict is ``config_runnable``. With ``--forcing on`` it can report
  ``run_ready``.

For seasonal checks, the validator keeps the dates you supply in
``model.control.start_time`` and ``model.control.end_time``. If either is
omitted or ``null``, it can read the files named in ``model.control.forcing.file``
even with ``--forcing off``. It takes a missing start date from the first
timestamp in the loaded forcing series and a missing end date from the
last. Only the start date changes the seasonal checks and suggestions. If it
is still unknown, the validator warns and skips them. Even with the full forcing
checks off, the loader can reject an invalid soil moisture value (``sm``)
and leave missing dates unknown.

A dry run accepts one or more files. A missing or unreadable file is reported
as an error for that file, and the others are still checked. The overall
verdict is the worst one among the files. Without ``--dry-run``,
``suews validate`` takes a single file.

For complete usage options and advanced features, use:

.. code-block:: bash

    suews validate --help
    suews schema migrate --help
    suews schema version --help

Python Equivalents
~~~~~~~~~~~~~~~~~~

:func:`~supy.validate_config` runs the same validator in memory. By default it
writes no files and skips the forcing checks (``forcing="off"``), so its
verdict is at most ``config_runnable``. Pass ``forcing="on"`` with a YAML file
path to evaluate ``run_ready``, and the saved state as ``checkpoint=`` if the run
continues from one.

With ``forcing="off"``, the validator can still read the forcing file for
missing dates. For a YAML path, it resolves relative forcing filenames
from the YAML file's directory after following symbolic links. For a
plain mapping, such as a Python dictionary, it uses the current working
directory.

The start month determines which monthly mean air temperature the
validator uses from the site's climatology. In one example with
``model.control.start_time`` omitted, the January file beside the YAML
gave a suggested temperature of 4.79 degrees C for the first paved layer.
Passing the same configuration as a mapping picked up a July file of
the same name in the working directory and gave 17.74 degrees C.

``accept=["sites[0].initial_states.grass.alb_id"]``
applies the suggestions named in the list (see `Accepting chosen suggestions`_).
The changes are only in the report, unless you add ``write_outputs=True`` with a
YAML file path to write them to ``updated_config.yml``. For a loaded simulation,
:meth:`~supy.SUEWSSimulation.check_readiness` adds the forcing, run-period and
backend checks, and the check of the saved state if the simulation was made from
one; note that it defaults to ``mode="dev"``, whereas ``suews validate`` (see
:ref:`api_command_line`) and :func:`~supy.validate_config` default to the public
profile. Both return a :class:`~supy.ValidationReport`. See
:doc:`/api/simulation` and :doc:`/auto_examples/index` for Python usage examples.

Older files and outdated names
------------------------------

What ``suews validate`` does with an older file depends on the
``schema_version`` label in the file:

- **Labelled with an older version**: the file is converted in memory, in the
  same way as when SUEWS loads it, and the converted configuration is checked.
  The report carries a warning that lists the changes, and
  ``updated_config.yml`` holds the converted configuration. A file that cannot be
  converted, for example because a name is misspelt, is refused and the report
  says why. Some labels cannot be checked against the contents, so make sure that
  the label is right.
- **Labelled with a version that SUEWS does not know, or a newer one**: an error.
- **No label**: the file is read as a current one and is not converted. The sample
  configurations of releases 2025.10.15 to 2026.4.3 had no label, so a file made
  from one of them gives a long list of missing and unknown parameters. Do not
  correct the names by hand: convert the file first, then validate the result.

  .. code-block:: bash

      suews convert -i config.yml -o config_converted.yml
      suews validate config_converted.yml

  ``suews convert`` lists the changes it makes. If it cannot tell which release
  wrote the file, it stops and asks for the release with ``--from`` (see
  :ref:`yaml_unsigned_release_configs`).

In a file for the current version, an outdated name such as ``soildepth`` for
``soil_depth`` is an error, with or without ``--dry-run`` and whatever
``--science-fixes`` says. ``suews validate`` does not rename it: correct the name
in your file, with the help of the current name in the message where the
validator knows it, and validate again.

Site Longitude and Resolved Engine Input
----------------------------------------

Use ``sites[*].properties.lng`` for longitude. The public configuration model
accepts ``lng`` and reports ``lon`` as an unknown site property. ``lng`` is
required: a site without it is a blocking error, and SUEWS refuses to load the
file.

Resolved input for the standalone ``suews-engine run`` command must contain
finite values for ``lat``, ``lng``, ``alt``, ``timezone``, ``surfacearea`` and
``z`` at every site it reads. Use the data model to export a source
configuration with defaults resolved before invoking the native engine.

Scientific Fix Policy
---------------------

``--science-fixes`` controls whether scientific initialisation transformations
are suggested, written, or skipped (see :ref:`api_command_line` for the CLI
default, and :ref:`validation_rulebook` for every scientific rule and its fix
policy):

- ``suggest``: report scientific initialisation transformations as suggested
  updates without writing them to YAML, except those that you name with
  ``--accept``.
- ``apply``: apply the same transformations to the output YAML and record each
  change under **APPLIED UPDATES**.
- ``off``: run scientific validation checks only, without collecting or
  applying scientific transformation suggestions.

Climatology-derived values are initialisation suggestions, not scientific truth.
They may be inappropriate for observed initial states, spin-up workflows,
historical timezone settings, or specialist case studies.

Accepting chosen suggestions
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

To apply some of the suggestions and leave the others, name them with
``--accept``:

1. Run ``suews validate config.yml`` and read **SUGGESTED UPDATES** in
   ``report_config.txt``. The name of a suggestion follows ``Accept as:``, for
   example ``sites[0].initial_states.grass.alb_id``. It is the position of the
   suggestion in the file, with sites counted from 0. An error or warning that
   the validator can correct has such a name too, under **ACTION NEEDED** or
   **REVIEW ADVISED**. In the JSON output the same name is under ``accept_as``. A
   dry run gives the names only with ``--format json``.
2. Run the command again with the names you choose. Put each name in double
   quotes, because it contains brackets:

   .. code-block:: bash

       suews validate --accept "sites[0].initial_states.grass.alb_id" --accept "sites[0].initial_states.{paved, bldgs}" config.yml

``updated_config.yml`` then holds the accepted changes. The report lists them
under **APPLIED UPDATES** and the remaining ones under **SUGGESTED UPDATES**.
Your own file is not changed, and each run starts from it again, so give all the
names that you choose from one report in one command.

A name takes the one suggestion that has it. Two forms take several:

- ``PLACE.{a, b}`` takes ``PLACE.a`` and ``PLACE.b``. The report groups names in
  this way: copy all that follows ``Accept as:``, or delete the entries that you do
  not want.
- ``PLACE.*`` takes every suggestion below ``PLACE``, for example
  ``"sites[0].initial_states.*"``.

A name must match a suggestion that the same command lists without
``--accept``. If one name does not, no suggestion is applied and no file is
written, the exit code is ``1``, and the message gives the right name where the
validator can tell.

An error in the file can get in the way. The exit code is then ``1``, and there
are three cases:

- The report does not list the suggestions, for example because the land-cover
  fractions do not add up to 1. Their names are then refused.
- The report lists the suggestions, but none of the accepted ones is applied, for
  example because the forcing file is not found or two sites have the same
  ``gridiv``. The report says so in a warning.
- The accepted changes are made and the error remains, for example a missing
  building height.

**APPLIED UPDATES** shows what was written. Correct the errors in your file and
run the command again.

If every error has a name itself, you can also accept those names first, in one
command, and then choose from the new report by running the command on
``updated_config.yml``. The second run writes ``updated_updated_config.yml`` and
``report_updated_config.txt``. One mistake can be listed twice, once without a
name, as for a missing ``enddls``: its one name is enough.

``--accept`` works with ``--dry-run``, where every file must have the suggestions
that you name. Add ``--format json`` to see the accepted changes, or the warning
that they were not made, because the text output of a dry run may list neither.
``--accept`` cannot be combined with
``--science-fixes apply`` or ``off``.

Output Files
------------

When you run ``suews validate config.yml`` (without ``--dry-run``), it writes
beside the input file:

- ``updated_config.yml`` - the configuration that was checked, with any changes
  made by ``--science-fixes apply`` or ``--accept``. A required option missing
  from ``model.physics`` is added with the value ``null`` for you to fill in,
  unless the report suggests correcting a misspelling (see `Missing physics
  options`_). The file is also written when blocking errors remain, so it does
  not show that the configuration is valid
- ``report_config.txt`` - the consolidated validation report
- ``report_config.json`` - the same findings in machine-readable form, with the
  keys ``overall_status``, ``verdict``, ``findings`` and ``rule_evaluations``.
  It is identical to ``data.validation_report`` in the ``--format json`` output
  of the same command (see `JSON Output`_)

The usual names are ``updated_<file name>``, ``report_<file stem>.txt`` and
``report_<file stem>.json``. For a symbolic link they follow the target and
the files are written beside it.

If the target has no YAML extension, the updated copy gets one so you can
validate or run it directly. For example, a link from ``config.yml`` to
``dataset`` gives ``updated-dataset.yml``, ``report-dataset.txt`` and
``report-dataset.json``. If any of those names is taken, all three get the
first available suffix before the extension, starting with ``-2``. Use the
path printed by the command or ``data.updated_yaml`` in the JSON output.

Some failures leave files out:

- When the input cannot be read as YAML, or ``--stop-on-error`` stops at an
  experimental feature in public mode, nothing is written and the errors appear
  in the terminal output only. Files from an earlier run stay as they were, so do
  not read them as the result of this one.
- When the file is read but refused as a whole, for example because its
  ``schema_version`` is unknown or it cannot be converted, only the two reports are
  written, and an earlier ``updated_config.yml`` is removed. For a link to a
  target without a YAML extension, earlier copies stay in place. In either
  case ``data.updated_yaml`` is ``null``.
- When a name given with ``--accept`` matches no suggestion, nothing is written
  and files from an earlier run stay as they were. This also holds when the file is
  refused as a whole.
- When an output file cannot be written, earlier output files are kept and the
  verdict is ``incomplete``.

Missing physics options
~~~~~~~~~~~~~~~~~~~~~~~

What to change in ``updated_config.yml`` depends on why the option is missing:

- **It was left out.** Replace ``null`` with one of the option's names. A nested
  choice replaces the whole ``value: null`` line, for example with
  ``narp: {ldown: air}`` under ``net_radiation``. The entry for ``snow`` is
  called ``snow_use``.
- **It is misspelt** and the report suggests the right name. Correct the name in
  place. No ``null`` entry is added. If the report suggests no name, fill in the
  new entry and delete the misspelt one.
- **It has an old name**, such as ``netradiationmethod``. Write the old choice as
  a current option name in the new entry, then delete the old key. If the whole
  file was written for an older SUEWS version, run ``suews convert`` on the
  original instead.
- **There is no** ``null`` **entry**, for example because the option has a
  default, or because ``physics`` is absent, is written on one line or is shared
  through a YAML anchor. Add the option yourself, and delete any misspelt one.

Understanding Reports
---------------------

Reports use stable action sections:

- **ACTION NEEDED**: blocking validation errors that must be fixed before the
  configuration can be used.
- **REVIEW ADVISED**: warnings that are not blockers but should be reviewed.
- **SUGGESTED UPDATES**: scientific initialisation changes proposed when
  ``--science-fixes suggest`` is used.
- **APPLIED UPDATES**: scientific transformations applied because
  ``--science-fixes apply`` was selected or ``--accept`` named them.
- **INFO**: non-blocking notes.

The header records the validation mode and the readiness verdict
(``# Readiness:``). Two more lines appear when they apply: ``# Checks that could
not run`` names the rules that had to be left out because of another error, and
``# Validation stopped after a check reported an error; later checks did not
run.`` marks a run that ended early, because of ``--stop-on-error`` or because
the file was refused, for example for its ``schema_version`` label.

Example excerpt for a configuration with buildings from which the line for the
building height, ``bldgh``, was deleted. Long messages are shortened to ``...`` and
the other sections are left out:

.. code-block:: text

    # SUEWS Validation Report
    # ==================================================
    # Mode: Public
    # Readiness: cannot_run
    # Checks that could not run (5): backend_readiness, critical_physics_nulls, ...
    # ==================================================

    ## ACTION NEEDED
    - Found (1) critical configuration consistency error(s):
    -- bldgh: sites[0] (KCL), land_cover.bldgs: bldgh is None but bldgs.sfr=0.38 > 0
       Location: sites[0].properties.land_cover.bldgs.bldgh

    ## SUGGESTED UPDATES
    - Suggested (18) scientific initialisation update(s).
    ...
    - Source of 1 update(s): Seasonal vegetation albedo initialisation ...
    -- Set seasonal albedo for winter on grass based on (alb_min, alb_max):
       sites[0].initial_states.grass at site [1]: alb_id 0.18 -> 0.21
       Accept as: sites[0].initial_states.grass.alb_id

Suggested and applied updates are grouped by the source of the new values and
then by reason. Blocks that change in the same way share a line, with their names
in braces, as in ``initial_states.{paved, bldgs}``. ``Accept as:`` gives the names
for ``--accept`` (see `Accepting chosen suggestions`_). Paths count sites from 0,
while ``at site [1]`` gives the ``gridiv`` of the site. Numbers are shortened for
reading; the JSON output holds them in full.

An error or warning may carry a suggested fix. ``Suggested fix (--science-fixes
apply can make it)`` marks a change that the validator can make for you, with that
option or with ``--accept``, and ``Suggested fix (guidance)`` marks advice to
follow by hand. If another blocking error remains in the file, an ``apply`` run may
leave some changes unmade: check **APPLIED UPDATES** for what was written.

Exit Codes
----------

- ``0`` - no blocking error was found. The verdict can be ``run_ready``,
  ``config_runnable`` or ``partial``, and there may be warnings or suggestions
- ``1`` - a blocking error was found, a rule could not finish, an output file
  could not be written, a name given with ``--accept`` matched no suggestion, or
  the input file could not be read (for example it does not exist, is not valid
  YAML, or does not end in ``.yml`` or ``.yaml``)
- ``2`` - the command was not used correctly: no file, an unknown option, more
  than one file without ``--dry-run``, or ``--accept`` together with
  ``--science-fixes apply`` or ``off``

JSON Output
-----------

``--format json`` prints one JSON object on stdout with the keys ``status``,
``data``, ``errors``, ``warnings`` and ``meta``. It is printed for exit codes
``0`` and ``1``; exit code ``2`` gives a plain-text message instead. Deprecation
notices go to stderr, so stdout stays parseable.

``status`` is ``error`` when there is a blocking error, ``warning`` when there
are only warnings and ``success`` otherwise. It does not show whether all checks
ran, so use the verdict to decide whether a configuration has passed.

``data`` depends on the command:

- Without ``--dry-run``: ``file``, ``validation_report`` (the content of
  ``report_config.json``), ``findings`` (the same list as in the report),
  ``verdict``, ``report_file`` and ``updated_yaml``. The last two are ``null``
  when the file was not written.
- With ``--dry-run``: ``files``, ``is_valid`` and ``verdict`` (the worst one
  among the files). Each entry in ``files`` has ``file``, ``valid``,
  ``error_count``, ``verdict``, ``findings`` and ``rule_evaluations``.
  ``is_valid`` and ``valid`` only say that no blocking error was found, so they
  are also ``true`` for ``partial``.

``errors`` lists the blocking findings and ``warnings`` the findings of severity
``WARNING`` that do not block. Suggestions, notes and applied fixes are in
``findings`` only. An entry in ``errors`` or ``warnings`` is the finding with the
``file`` it belongs to. There, ``code`` is a number for the broad kind of failure,
and the problem code is in ``issue_code``.

Findings
~~~~~~~~

Every finding has these keys:

- ``code``: the kind of problem, for example ``field.missing`` (see
  :ref:`validation-problem-codes`).
- ``rule_id``: the rule that reported it (see :ref:`validation_rulebook`).
- ``severity``: ``ERROR``, ``WARNING``, ``INFO``, ``SUGGESTION`` or
  ``APPLIED_FIX``.
- ``message``: the explanation.
- ``yaml_path``: the full path from the top of the file, for example
  ``sites[0].properties.land_cover.bldgs.bldgh``. Sites and layers are numbered
  from 0 in the order they appear in the file. It is ``null`` when the finding
  is not about one place in the file.
- ``site_gridid`` and ``site_index``: the ``gridiv`` of the site and its position
  in the file, counted from 0. Either can be ``null``.
- ``category``: the topic, for example ``LAND_COVER``.
- ``suggested_value``: the value that every change proposes (a list that repeats
  one value counts as that value), or ``null`` when there is none or the changes
  propose different values.
- ``applied_fix``: ``true`` when the change was made (in a dry run, in memory
  only).
- ``verdict``: what to do about the finding, for example ``needs_input`` (see
  :ref:`the finding verdicts <validation-rulebook-verdicts>`), or ``null``.

These keys appear only when they have something to say:

- ``action_kind``: ``tool_apply`` when ``--science-fixes apply`` or ``--accept``
  can make the change, ``guidance`` when it is advice to follow by hand.
- ``accept_as``: the name of a change that a tool can make, to give to
  ``--accept``. It is left out once the change has been applied.
- ``source``: where the proposed values come from.
- ``changes``: the proposed or applied changes, one entry per path, with
  ``yaml_path``, ``action`` and ``suggested_value``, and with ``current_value``
  and ``unit`` where known. The ``action`` is ``set``, ``delete`` or
  ``nullify_tree``. The last one applies to a block: it sets the values listed in
  ``current_value``, by their paths inside the block, to ``null`` and keeps any
  others, because the model may still read them.
- ``also_reported_by``: other rules that found the same problem.
- ``blocked_rules``: rules that could not run because of this finding.

Rule evaluations
~~~~~~~~~~~~~~~~

``rule_evaluations`` says what became of each rule, so that a check that did not
run cannot be mistaken for one that passed. Each entry has ``rule_id``,
``status``, ``verdict``, ``blocks``, ``issue_count`` and ``error``. The
``status`` is one of:

- ``completed``: the rule ran. ``issue_count`` says how many findings it
  made. The number in ``findings`` can differ, because findings about the same
  problem are merged.
- ``not_applicable``: the rule was not needed. ``reason`` is
  ``inapplicable_physics`` when the physics options in use do not call for it,
  or ``disabled`` when the check was switched off, for example the forcing check
  in a dry run, or was left to another check.
- ``blocked``: the rule could not run. ``reason`` is ``invalid_input`` (a value
  it needs is wrong; ``blocked_by`` lists the paths), ``upstream_failed`` (an
  earlier check reported an error), ``parse_failed`` (the file could not be
  read), ``deferred_input`` (the forcing data it needs were not loaded) or
  ``backend_unavailable`` (the SUEWS engine could not be loaded; ``error`` holds
  the reason).
- ``incomplete``: the rule failed while running. ``error`` holds the reason, and
  the verdict of the whole run is ``incomplete``.

A rule that never started may have no entry. This happens after
``--stop-on-error``, when the file could not be read or was refused, and in a
``partial`` run.

CI/CD Integration
-----------------

Save the JSON first, then test the verdict. The examples use
`jq <https://jqlang.org>`_, which is already installed on GitHub's Ubuntu
runners. For GitHub Actions:

.. code-block:: yaml

    - name: Validate SUEWS configuration
      run: |
        suews validate --dry-run --format json config.yml > results.json
        jq -e '.data.verdict == "config_runnable" or .data.verdict == "run_ready"' results.json

GitHub Actions stops at the first command that fails, so the step fails when
``suews validate`` finds a blocking error. The ``jq -e`` line also fails the step
when the verdict is ``partial``, for which the exit code is ``0``. The reasons for
a failure are in ``results.json``; to read them as text, run
``suews validate --dry-run config.yml``.

.. warning::

   Do not pipe ``suews validate`` straight into ``jq`` in a check. A shell pipe
   returns the exit code of its last command, so a ``jq`` filter that works hides
   a validation that failed.

To check the forcing data as well, add ``--forcing on`` and accept only
``run_ready``.

Batch Processing
~~~~~~~~~~~~~~~~

A dry run takes all the files at once. This script lists the verdict of each
file, and its exit code is ``0`` only when all of them pass:

.. code-block:: bash

    #!/bin/bash
    suews validate --dry-run --format json configs/*.yml > results.json
    jq -r '.data.files[] | "\(.verdict)  \(.file)"' results.json
    jq -e '.data.verdict == "config_runnable" or .data.verdict == "run_ready"' results.json > /dev/null

Troubleshooting
---------------

**"Command not found"**
   Install SuPy: ``pip install supy``

**"File not found"**
   Check the file path and ensure the file exists.

**"The updated file still fails"**
   ``updated_config.yml`` is written even when blocking errors remain. Fix the
   items under **ACTION NEEDED** in ``report_config.txt``, then validate again.

**"Unknown parameter"**
   The name is misspelt or outdated. If an earlier release wrote the file, use
   ``suews convert`` first. See `Older files and outdated names`_.
