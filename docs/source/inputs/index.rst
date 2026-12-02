:doc-source: hand-written

.. _inputs_main:

Input Files
===========

This section provides detailed documentation for SUEWS input files.

SUEWS supports two formats for providing input parameters:

1.  **YAML format**: The current, recommended format using a single ``config_suews.yml`` file. It is designed to be more user-friendly and maintainable.
2.  **Table-based format**: The legacy format, which is deprecated: ``suews run`` still accepts a ``RunControl.nml`` file for backward compatibility but prints a deprecation warning. Convert existing inputs to YAML with ``suews convert``.

.. toctree::
   :maxdepth: 1
   :caption: YAML-based Input Format

   yaml/index
   yaml/layer-conventions
   forcing-data
   timestamp-convention
   surface-data-preparation
   yaml/config-reference/index

.. toctree::
   :maxdepth: 1
   :caption: Tools and Utilities

   converter
   transition_guide
   units_migration_guide
   yaml/validation

.. toctree::
   :maxdepth: 1
   :caption: Table-based Input Format (Legacy - Deprecated)

   tables/index
