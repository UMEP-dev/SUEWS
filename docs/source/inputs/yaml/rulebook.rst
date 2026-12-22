:doc-source: generated
:doc-generator: docs/generate_rulebook_rst.py

.. _validation_rulebook:

Validation rulebook
===================

Use this rulebook to look up messages from ``suews validate`` (see
:ref:`validation` for how to run the validator). Each finding in a
report carries three identifiers:

- **Problem code** (``domain.problem``, such as ``field.missing``): the
  kind of problem. Look it up in :ref:`Problem codes <validation-problem-codes>`.
- **Rule ID** (such as ``schema_completeness``): the rule that reported it.
  Use the site search box (or browse the pages below and find by ``Rule ID``).
- **YAML path** (such as ``sites[0].gridiv``): the location in your
  configuration file to inspect or edit.

New to validation reports? Start with
:ref:`Reading the rulebook <validation-rulebook-reading>` for blocking
levels, badges, and what each verdict means.

To see every check on one setting, and the settings that have none, use
:ref:`Checks by configuration field <validation-rulebook-field-coverage>`.

.. toctree::
   :maxdepth: 1
   :caption: Guide

   rulebook/reading-the-rulebook

.. toctree::
   :maxdepth: 1
   :caption: Configuration checks

   rulebook/model
   rulebook/site
   rulebook/land-cover
   rulebook/building
   rulebook/field-coverage

.. toctree::
   :maxdepth: 1
   :caption: Diagnostics and codes

   rulebook/diagnostics
   rulebook/problem-codes
