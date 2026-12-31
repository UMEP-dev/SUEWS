:doc-source: generated
:doc-generator: docs/generate_rulebook_rst.py

.. _validation-rulebook-reading:

Reading the rulebook
====================

Every entry in the rulebook explains what the validator checks, when it
applies, and which YAML fields or problem codes it relates to. This page
explains the blocking levels, badges, and report verdicts you will see.

.. _validation-rulebook-levels:

Blocking levels
---------------

Running ``suews validate config.yml`` uses the **public** mode by default.
To run experimental schemes while treating them as warnings instead of
errors, pass ``suews validate --mode dev config.yml``.

Each rule carries a default blocking level. Only **errors** emitted by a
rule can block; non-blocking warnings from the same rule never stop a run.
Counts include both configuration checks and diagnostics.

.. list-table:: Blocking levels
   :header-rows: 1
   :widths: 18 44 12 13 13
   :class: rulebook-table

   * - Level
     - What it means
     - Rules
     - Blocks in ``public``
     - Blocks in ``dev``
   * - :bdg-danger:`Required`
     - Must hold in every mode; violations would crash or invalidate a run.
     - 103
     - yes
     - yes
   * - :bdg-warning:`Experimental`
     - Use of an experimental scheme.
     - 1
     - yes
     - no
   * - :bdg-info:`Advisory`
     - Scientific guidance; never blocks a run.
     - 28
     - no
     - no

.. _validation-rulebook-badges:

Fix and readiness badges
------------------------

Outline badges appear beside a rule's title when it can propose or
apply a fix, or when it also inspects run-time inputs beyond the YAML
file. Hover over or click any badge on a rule page to open a short
explanation in place without leaving the page.

.. list-table:: Fix and readiness badges
   :header-rows: 1
   :widths: 20 80
   :class: rulebook-table

   * - Badge
     - Meaning
   * - :bdg-success-line:`auto-fix`
     - Can apply a unique, non-physics fix automatically. Check ``applied_fix`` in your report to confirm whether a change was written.
   * - :bdg-primary-line:`suggest`
     - Can propose a fix that changes physics or removes values. Applied only when you ask for it: ``suews validate --accept`` applies the suggestions that you name, and ``--science-fixes apply`` applies them all. Check ``applied_fix`` in your report.
   * - :bdg-secondary-line:`run-ready`
     - Also checks run-time inputs (forcing data, run period, a saved state if one is given, or simulation backend), not just the YAML file.

.. _validation-rulebook-verdicts:

Can I run this configuration?
-----------------------------

The overall **readiness verdict** at the top of a validation report
(``# Readiness:``) tells you whether the configuration can run:

- ``run_ready``: The YAML configuration and all run-time checks (forcing data, run period, backend) passed without blocking errors. Ready to simulate. A saved state is checked only when one is given: see :ref:`validation-rulebook-saved-states`.
- ``config_runnable``: The YAML configuration is valid and passed without blocking errors. Run-time checks (such as forcing data) were skipped or not requested (for example during ``--dry-run`` without ``--forcing on``).
- ``cannot_run``: At least one blocking error or ``needs_input`` finding remains. Fix those items and re-run validation.
- ``incomplete``: A rule could not finish running. Check the error message before relying on the rest of the report.
- ``partial``: Only part of the configuration checks ran, and those found no blocking error. ``suews validate`` is not expected to end this way. If it does, do not treat the configuration as passed.

What should I do about a finding?
---------------------------------

Each individual entry in a report also carries a **finding verdict**
describing the next step:

- ``auto_fix``: a unique, non-physics, non-destructive fix the validator may apply.
- ``suggest``: a unique fix that changes physics or removes values, applied only with consent.
- ``choose``: several possible fixes; the user chooses one.
- ``needs_input``: a blocking finding with no automatic fix; the user must edit the configuration.
- ``notice``: a non-blocking finding with no automatic fix.
- ``incomplete``: the rule could not finish; always blocks.

.. _validation-rulebook-saved-states:

Runs that continue from a saved state
-------------------------------------

Rules marked *Continued runs* judge the saved starting values, or leave
out their corrections of starting values, as each entry says. When the
saved state fits the configuration, the rules that judge starting values
use each grid's own saved values in place of the corresponding values in
``initial_states``. For example, the validator checks whether the saved
amount of soil water beneath the paving exceeds the configured soil store
capacity.

If the grids, time step or number of layers do not match, the restart
check refuses the saved state and these rules skip the starting values.
The restart check compares the number of layers only once the engine
accepts the configuration.

These rules report only errors about a saved value. Their warnings and notes
are left out, because an earlier run reached the value, and so are the fixes
that set starting values.

The starting values in the configuration must still be ones a configuration
can hold, or it cannot be loaded: an ``alb_id`` between ``alb_min`` and
``alb_max``, for example.

Some fields under ``initial_states`` still supply inputs at every time step.
With ``model.physics.storage_heat: ehc`` and
``model.physics.ehc_surface_coupling: explicit``, keep the configured boundary
temperatures unchanged when continuing the same simulation. If the first site
has paving, changing the temperature below it
(``sites[0].initial_states.paved.tin``) can change the sensible heat flux even
when the verdict is ``run_ready``.

``suews validate`` takes no saved state, so it judges the run as one that
starts from the values in the configuration. To check the continued run, give
its dates in the configuration and check it in Python with
:func:`~supy.validate_config`. The saved state is the file ending in
``_SUEWS_checkpoint.json`` that ``suews run`` or
:meth:`~supy.SUEWSSimulation.save` wrote for the earlier run (see
:ref:`suews_checkpoint`):

.. code-block:: python

    import supy

    report = supy.validate_config(
        "next_period.yml",
        forcing="on",
        checkpoint="Output/KCL_SUEWS_checkpoint.json",
    )
    print(report.verdict)
    for error in report.errors:
        print(error.message)

Or make the simulation with :meth:`~supy.SUEWSSimulation.from_checkpoint`, load
its forcing with :meth:`~supy.SUEWSSimulation.update_forcing` and call
:meth:`~supy.SUEWSSimulation.check_readiness`. If you give dates to
:meth:`~supy.SUEWSSimulation.run`, give it the same ones. With the forcing at
hand, both ways refuse a run that does not start where the saved state ends.

.. _validation-rulebook-fields:

Lines shown under each rule
---------------------------

- :bdg-secondary-line:`Problem codes`: clickable ``domain.problem`` codes
  that this rule can emit in your report.
- :bdg-secondary-line:`YAML settings`: configuration paths this rule reads
  (``sites[*]`` stands for each entry in the ``sites`` list, such as
  ``sites[0]`` in a report). Where a rule reads many settings of one block,
  the block is named with their number. Click any path to open the
  :doc:`YAML Configuration Reference <../config-reference/index>`.
- :bdg-secondary-line:`May update`: configuration paths this rule can
  change when a fix is applied.

These summaries describe each rule's default policy. An individual finding's
text in your report always states what happened for your specific file.
